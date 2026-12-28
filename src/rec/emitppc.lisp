;;;; emitppc.lisp - writing a block's PPC64 code: the host layer of the recompiler on PowerPC 64 (ELFv1 / Cell PPU).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PPC64 host supplies the forms for the scalar protocol in emit.lisp and
;;;; the thin instruction hooks for host-neutral aot.lisp. Every 32-bit big-endian
;;;; word is an encoding of src/isa/ppc (DEFPPU) with its fields filled via PPCW,
;;;; so no opcode bit pattern is duplicated by hand.
;;;;
;;;; A block is a function uint32_t block(state *cpu, uint8_t *mem[, chain *c]), PPC64 ELFv1:
;;;;
;;;;   frame (272 bytes, 16-byte aligned; 0..47 linkage area with 40(r1) TOC save, 48..111
;;;;          parameter save area, 112(r1) chain record, 120..256(r1) r14..r31, 288(r1) caller LR):
;;;;   exit:   ld r14..r31, 120..256(r1); ld r0, 288(r1); mtlr r0; addi r1, r1, 272; blr
;;;;   entry:  mflr r0; std r0, 16(r1); stdu r1, -272(r1)
;;;;           std r14..r31, 120..256(r1) [; std r5, 112(r1) when chained]
;;;;           mr context, r3; mr membase, r4
;;;;           ld alias, off(context)     (each hot guest GPR)
;;;;           ... one guest instruction after the other ...
;;;;           std alias, off(context)    (each one written)
;;;;           pc = npc = the next guest address; r3 = instructions run; b exit
;;;;
;;;; PPC64 ELFv1 Official Procedure Descriptor (OPD: 16-byte {u64 entry, u64 toc}) contract:
;;;;   (a) JIT -> C calls (rec-emit-entry-call, used by fallbacks and runtime helpers):
;;;;       On PPC64 ELFv1 (PS3 GameOS LV2 and big-endian ppc64), a C function pointer is the
;;;;       address of its 16-byte OPD (+0: code entry, +8: callee TOC). rec-emit-entry-call
;;;;       saves caller's r2 into the ELFv1 TOC save slot 40(r1), loads entry into r0 and
;;;;       callee TOC into r2 from the OPD, calls via mtctr/bctrl, and restores r2 from 40(r1).
;;;;       (AOT mode emits bl + nop so the ELF linker can insert a TOC stub rewriting nop to ld r2, 40(r1).)
;;;;       Under ELFv2 (the switch :ppc-elfv2, musl's ppc64 and the PS3 kit's own code) a pointer is the
;;;;       code's address: it stays in r12 for the callee, and r2 is saved at 24(r1) (src/core/abi.lisp,
;;;;       :host-call, REC-PPC-CALL-TARGET).
;;;;   (b) C -> JIT entry vs JIT -> JIT transfers:
;;;;       JIT-to-JIT jumps (inline link cells, table probe stub calls/hits, post-prologue chain
;;;;       jumps) branch directly to raw JIT code entry addresses without an OPD. When C code
;;;;       (tools/ctil/resolute/lv2/ or tools/cbcaot/) invokes a JIT block through a C function
;;;;       pointer on ELFv1, a 16-byte OPD {block_entry, toc} is required (wired in the platform
;;;;       resolute / Slice 2 cbcaot_ppc64).
;;;;
;;;; Context (r23) and membase (r22) live in callee-saved registers (by regmap-derive),
;;;; so calls into the interpreter or host functions preserve them without save/restore.
;;;; R0 (mflr/mtlr temp; RA=0 encodes literal 0), R3 (arg0/return), R11 (+ppc-ip0+) and
;;;; R12 (+ppc-ip1+) are the emitter's own registers (reserved via :own in regmap.lisp),
;;;; never assigned as base, temp, or alias registers.

(in-package :rec)

;;; ---- the encoder ------------------------------------------------------------------------------------

(define-rec-word-encoder (isa.ppc:ppu-host-isa) ppc-enc-insn ppcw rec-ppc
  :nop-word (ppcw ori :rs 0 :ra 0 :ui 0) :pool-pad t)

;; calling-convention registers and frame geometry derived from DEFABI (ppc64-elf / ppc64-elfv2)
;; 3 extra slots: 16-byte vector/FP scratch at :extra-base (16-byte aligned under ELFv1 and ELFv2) + 8-byte chain slot
(define-rec-abi-layout :ppc ppc-abi ppc-frame ppc-call-frame ppc-abi-val rec-ppc-chain-entry-off
  :extra-slots 3 :call-args 5 :chain-fixed-words 4 :host-call-fn ppc-host-call)

(defconstant +ppc-r0+   0  "r0: volatile scratch / LR temp (RA=0 reads as 0 in addi/ld/std)")
(defconstant +ppc-sp+   (ppc-abi-val :reg :sp) "stack pointer (DEFABI :sp)")
(defconstant +ppc-toc+  (ppc-abi-val :reserved :toc) "TOC pointer (DEFABI :reserved :toc)")
(defconstant +ppc-a0+   (ppc-abi-val :arg 0) "arg0 (DEFABI :args)")
(defconstant +ppc-a1+   (ppc-abi-val :arg 1) "arg1 (DEFABI :args)")
(defconstant +ppc-a2+   (ppc-abi-val :arg 2) "arg2 (DEFABI :args)")
(defconstant +ppc-ret0+ (ppc-abi-val :result 0) "integer return register (DEFABI :results)")
(defconstant +ppc-t2+   (ppc-abi-val :arg 3) "volatile scratch (chain record in linked exits / probe stub)")
(defconstant +ppc-t3+   (ppc-abi-val :arg 4) "volatile scratch (link cell in linked exits / probe stub)")
(defconstant +ppc-t4+   (ppc-abi-val :arg 5) "volatile scratch (preloaded guest PC / tag)")
(defconstant +ppc-t5+   (ppc-abi-val :arg 6) "volatile scratch (table base / temp)")
(defconstant +ppc-t6+   (ppc-abi-val :arg 7) "volatile scratch (index / mask / temp)")
(defconstant +ppc-ip0+  11 "r11: emitter scratch 0 (also probe stub return value)")
(defconstant +ppc-ip1+  12 "r12: emitter scratch 1 (ELFv2 entry-reg)")
(defconstant +ppc-tls+  (ppc-abi-val :reserved :tls) "thread pointer (DEFABI :reserved :tls)")

(defconstant +ppc-spr-lr+  256 "encoded SPR field for LR (8)")
(defconstant +ppc-spr-ctr+ 288 "encoded SPR field for CTR (9)")

(defconstant +ppc-bo-true+  12 "BO: branch if CR[BI] == 1")
(defconstant +ppc-bo-false+  4 "BO: branch if CR[BI] == 0")
(defconstant +ppc-bi-lt+     0 "CR0[LT]")
(defconstant +ppc-bi-gt+     1 "CR0[GT]")
(defconstant +ppc-bi-eq+     2 "CR0[EQ]")

(defmacro ppc-host-fact (key) (ppc-host-call key))
(defconstant +ppc-frame-size+         (ppc-abi-val :frame :size))
(defconstant +ppc-frame-neg-ds+       (ppc-abi-val :frame-neg-ds))
(defconstant +ppc-lr-caller-off+      (ppc-abi-val :frame :lr-caller-off))
(defconstant +ppc-lr-restore-ds+      (ppc-abi-val :lr-ds))
(defconstant +ppc-toc-save-slot+      (ppc-abi-val :frame :toc-save))
(defconstant +ppc-vscratch-slot+      (ppc-abi-val :frame :extra-base)
  "16-byte-aligned frame byte offset for VMX kit_u128 and scalar FP transfers")
(defconstant +ppc-chain-slot+         (+ (ppc-abi-val :frame :extra-base) 16))
(defconstant +ppc-save-base+          (ppc-abi-val :frame :save-base))
(defconstant +ppc-arg-frame-size+     (ppc-abi-val :cframe :size))
(defconstant +ppc-arg-frame-neg-ds+   (ppc-abi-val :cframe-neg-ds))
(defconstant +ppc-arg-save-base+      (ppc-abi-val :cframe :save-base))
(defmacro rec-ppc-call-target ()
  "CTR and what else the ABI's callee needs, from the pointer in r12: a descriptor's entry, and its TOC in r2; or the
   pointer itself, the code's address, which stays in r12 for the callee to find its TOC"
  (let ((d (ppc-host-call :descriptor)))
    (if d
        `(progn (rec-ppc (ppcw ld :rt +ppc-r0+  :ra +ppc-ip1+ :ds ,(ash (getf d :entry) -2)))
                (rec-ppc (ppcw ld :rt +ppc-toc+ :ra +ppc-ip1+ :ds ,(ash (getf d :toc) -2)))
                (rec-ppc (ppcw mtspr :rs +ppc-r0+ :spr +ppc-spr-ctr+)))
        (progn
          (unless (= (abi-reg-number (ppc-abi) (ppc-host-call :entry-reg)) +ppc-ip1+)
            (error "the ABI ~S wants the entry in ~A, and a call has it in r~D" (ppc-abi)
                   (ppc-host-call :entry-reg) +ppc-ip1+))
          '(rec-ppc (ppcw mtspr :rs +ppc-ip1+ :spr +ppc-spr-ctr+))))))

;;; ---- MD-form shift/mask, branch, and cache/barrier helpers ------------------------------------------

(defun ppc-md6 (m)
  "encode 6-bit MD-form mb/me value M (0..63) as (m[0:4] << 1) | m[5]"
  (declare (type u8 m))
  (logior (ash (logand m 31) 1) (ldb (byte 1 5) m)))

(defun rec-ppc-sldi (ra rs n)
  "emit sldi RA, RS, N (rldicr ra, rs, N, 63 - N) for 0 <= N <= 63"
  (declare (type u8 ra rs n))
  (let ((me (- 63 n)))
    (declare (type u8 me))
    (rec-ppc (ppcw rldicr :rs rs :ra ra :sh (logand n 31) :sh5 (ldb (byte 1 5) n) :me (ppc-md6 me))))
  nil)

(defun rec-ppc-srdi (ra rs n)
  "emit srdi RA, RS, N (rldicl ra, rs, (64 - N) mod 64, N) for 0 <= N <= 63"
  (declare (type u8 ra rs n))
  (let ((sh (logand (- 64 n) 63)))
    (declare (type u8 sh))
    (rec-ppc (ppcw rldicl :rs rs :ra ra :sh (logand sh 31) :sh5 (ldb (byte 1 5) sh) :mb (ppc-md6 n))))
  nil)

(defun rec-ppc-clrldi (ra rs n)
  "emit clrldi RA, RS, N (rldicl ra, rs, 0, N): clear leftmost N bits (keep low 64 - N bits)"
  (declare (type u8 ra rs n))
  (rec-ppc (ppcw rldicl :rs rs :ra ra :sh 0 :sh5 0 :mb (ppc-md6 n)))
  nil)

(defun rec-ppc-b (d lk)
  "emit B (LK 0) or BL (LK 1) with signed byte offset D"
  (declare (type u64 d) (type u8 lk))
  (rec-ppc (ppcw b :li (ldb (byte 24 2) d) :aa 0 :lk lk))
  nil)

(defun rec-ppc-bc (bo bi d)
  "emit BC BO, BI, D (signed byte offset)"
  (declare (type u8 bo bi) (type u64 d))
  (rec-ppc (ppcw bc :bo bo :bi bi :bd (ldb (byte 14 2) d) :aa 0 :lk 0))
  nil)

(defun rec-ppc-bc-long (bo bi)
  "emit a +/-32 MiB conditional branch (bc <inverted>, +8; b 0) -> patch pos for rec-patch-rel32"
  (declare (type u8 bo bi))
  (rec-ppc-bc (if (= bo +ppc-bo-true+) +ppc-bo-false+ +ppc-bo-true+) bi 8)
  (rec-ppc-b 0 0)
  *rec-pos*)

(defun rec-ppc-lwsync ()
  "emit lwsync (sync L=1, acquire/release memory barrier)"
  (rec-ppc (logior (ppcw sync) (ash 1 21)))
  nil)

;; [PPCISA] Book II 1.7: none is kept; eieio, lwsync and sync
(define-rec-order :keeps ()
  :barriers (((:ss) 2 (rec-ppc (ppcw eieio)))
             ((:ll :ls :ss) 3 (rec-ppc-lwsync))
             ((:ll :ls :ss :sl) 9 (rec-ppc (ppcw sync)))))

(defun rec-ppc-emit-icache-sync (addr-reg)
  "emit PowerISA Book II Section 1.8 cross-thread cache-line sync for ADDR-REG:
   dcbst 0, r; sync; icbi 0, r; sync; isync (20 bytes; safe across both Cell PPU SMT threads)"
  (declare (type u8 addr-reg))
  (rec-ppc (ppcw dcbst :ra 0 :rb addr-reg))
  (rec-ppc (ppcw sync))
  (rec-ppc (ppcw icbi :ra 0 :rb addr-reg))
  (rec-ppc (ppcw sync))
  (rec-ppc (ppcw isync))
  nil)

;;; ---- moves and 64-bit constant materialization ------------------------------------------------------

(defun rec-mov (dst src)
  "host register DST = SRC (mr dst, src = or dst, src, src)"
  (declare (type u8 dst src))
  (unless (= dst src)
    (rec-ppc (ppcw or :rs src :ra dst :rb src)))
  nil)

(defun rec-mov-imm (r v)
  "materialize any 64-bit value V into register R compactly without clobbering any other register"
  (declare (type u8 r) (type u64 v))
  (cond
    ;; signed 16-bit: li r, v
    ((= v (wrap 64 (sext 16 v)))
     (rec-ppc (ppcw addi :rt r :ra 0 :si (ldb (byte 16 0) v))))
    ;; signed 32-bit: lis r, hi16 [; ori r, r, lo16]
    ((= v (wrap 64 (sext 32 v)))
     (let ((hi (ldb (byte 16 16) v)) (lo (ldb (byte 16 0) v)))
       (declare (type u32 hi lo))
       (rec-ppc (ppcw addis :rt r :ra 0 :si hi))
       (when (/= lo 0)
         (rec-ppc (ppcw ori :rs r :ra r :ui lo)))))
    ;; unsigned 32-bit (bit 31 set, upper 32 bits zero): li r, 0; oris r, r, hi16 [; ori r, r, lo16]
    ((= (ldb (byte 32 32) v) 0)
     (let ((hi (ldb (byte 16 16) v)) (lo (ldb (byte 16 0) v)))
       (declare (type u32 hi lo))
       (rec-ppc (ppcw addi :rt r :ra 0 :si 0))
       (when (/= hi 0)
         (rec-ppc (ppcw oris :rs r :ra r :ui hi)))
       (when (/= lo 0)
         (rec-ppc (ppcw ori :rs r :ra r :ui lo)))))
    ;; general 64-bit: load upper 32 bits, shift left 32, OR lower 32 bits
    (t
     (let ((w3 (ldb (byte 16 48) v))
           (w2 (ldb (byte 16 32) v))
           (w1 (ldb (byte 16 16) v))
           (w0 (ldb (byte 16 0)  v)))
       (declare (type u32 w3 w2 w1 w0))
       (if (and (= w3 0) (< w2 #x8000))
           (rec-ppc (ppcw addi :rt r :ra 0 :si w2))
           (progn
             (rec-ppc (ppcw addis :rt r :ra 0 :si w3))
             (when (/= w2 0)
               (rec-ppc (ppcw ori :rs r :ra r :ui w2)))))
       (rec-ppc-sldi r r 32)
       (when (/= w1 0)
         (rec-ppc (ppcw oris :rs r :ra r :ui w1)))
       (when (/= w0 0)
         (rec-ppc (ppcw ori :rs r :ra r :ui w0))))))
  nil)

(defun rec-mov-imm32 (r v)
  "materialize low 32 bits of V into R (upper 32 bits may be sign-extended; safe for 8/16/32-bit stores and
   32-bit comparisons/ops): 1 word (li) when signed 16-bit, else 1-2 words (lis [+ ori])"
  (declare (type u8 r) (type u32 v))
  (let ((s (sext 32 v)))
    (declare (type (signed-byte 32) s))
    (if (and (>= s -32768) (<= s 32767))
        (rec-ppc (ppcw addi :rt r :ra 0 :si (ldb (byte 16 0) v)))
        (let ((hi (ldb (byte 16 16) v)) (lo (ldb (byte 16 0) v)))
          (declare (type u32 hi lo))
          (rec-ppc (ppcw addis :rt r :ra 0 :si hi))
          (when (/= lo 0)
            (rec-ppc (ppcw ori :rs r :ra r :ui lo))))))
  nil)

(defun rec-ppc-imm64-fixed (r v)
  "materialize any 64-bit value V into register R in exactly 5 words (20 bytes) so rec-cell-repatch-at
   can rewrite the link cell address in place"
  (declare (type u8 r) (type u64 v))
  (rec-ppc (ppcw addis :rt r :ra 0 :si (ldb (byte 16 48) v)))
  (rec-ppc (ppcw ori   :rs r :ra r :ui (ldb (byte 16 32) v)))
  (rec-ppc-sldi r r 32)
  (rec-ppc (ppcw oris  :rs r :ra r :ui (ldb (byte 16 16) v)))
  (rec-ppc (ppcw ori   :rs r :ra r :ui (ldb (byte 16 0)  v)))
  nil)

;;; ---- state and guest memory accesses ----------------------------------------------------------------

(defun rec-ppc-base-mem (size load r base off)
  "load (LOAD 1, zero-extended) or store SIZE bytes (1/2/4/8) of register R at [BASE + OFF] (BASE =/= 0)"
  (declare (type u8 size load r base) (type u32 off))
  (if (and (< off 32768) (or (/= size 8) (= (logand off 3) 0)))
      (rec-ppc
       (if (= load 1)
           (case size
             (1 (ppcw lbz :rt r :ra base :d off))
             (2 (ppcw lhz :rt r :ra base :d off))
             (4 (ppcw lwz :rt r :ra base :d off))
             (t (ppcw ld  :rt r :ra base :ds (ash off -2))))
           (case size
             (1 (ppcw stb :rs r :ra base :d off))
             (2 (ppcw sth :rs r :ra base :d off))
             (4 (ppcw stw :rs r :ra base :d off))
             (t (ppcw std :rs r :ra base :ds (ash off -2))))))
      (let ((addr (if (or (= base +ppc-ip0+) (and (= load 0) (= r +ppc-ip0+))) +ppc-ip1+ +ppc-ip0+)))
        (declare (type u8 addr))
        (rec-mov-imm addr off)
        (rec-ppc (ppcw add :rt addr :ra base :rb addr))
        (rec-ppc-base-mem size load r addr 0)))
  nil)

(defun rec-ppc-ctx (size load r off)
  "load or store SIZE bytes (1/2/4/8) of register R at [context + OFF]"
  (declare (type u8 size load r) (type u32 off))
  (rec-ppc-base-mem size load r (rec-reg :context) off))

(defmacro ppc-narrow (dst src width)
  "zero-extend SRC's low WIDTH bits into DST"
  (let ((vd (gensym "D")) (vs (gensym "S")) (vw (gensym "W")))
    `(let ((,vd ,dst) (,vs ,src) (,vw ,width))
       (declare (type u8 ,vd ,vs ,vw))
       (if (>= ,vw 64)
           (rec-mov ,vd ,vs)
           (rec-ppc-clrldi ,vd ,vs (- 64 ,vw))))))

(defmacro ppc-insert (dst src pos width)
  "insert SRC's low WIDTH bits into DST starting at bit POS (uses +ppc-ip0+ as temp; DST/SRC =/= +ppc-ip0+)"
  (let ((vd (gensym "D")) (vs (gensym "S")) (vp (gensym "P")) (vw (gensym "W")))
    `(let* ((,vd ,dst) (,vs ,src) (,vp ,pos) (,vw ,width)
            (mask (ash (1- (ash 1 ,vw)) ,vp)))
       (declare (type u8 ,vd ,vs ,vp ,vw) (type u64 mask))
       (rec-mov-imm +ppc-ip0+ (wrap 64 (lognot mask)))
       (rec-ppc (ppcw and :rs ,vd :ra ,vd :rb +ppc-ip0+))
       (if (< ,vw 64)
           (rec-ppc-clrldi +ppc-ip0+ ,vs (- 64 ,vw))
           (rec-mov +ppc-ip0+ ,vs))
       (when (> ,vp 0)
         (rec-ppc-sldi +ppc-ip0+ +ppc-ip0+ ,vp))
       (rec-ppc (ppcw or :rs ,vd :ra ,vd :rb +ppc-ip0+)))))

(define-rec-state rec-ppc-ctx ppc-narrow ppc-insert +ppc-ip0+ +ppc-ip1+ :custom-imm t)

(defun rec-store-state-imm (off width imm)
  "store IMM in a byte, halfword, or word of guest state using compact 1-2 word rec-mov-imm32"
  (declare (type u32 off imm) (type u8 width))
  (rec-mov-imm32 +ppc-ip1+ imm)
  (rec-ppc-ctx (rec-slot-bytes width) 0 +ppc-ip1+ off))

(defun rec-ppc-mem (load width r addr)
  "load (LOAD 1, zero-extended) or store WIDTH bits (8/16/32/64) of R at [membase + ADDR] (native big-endian)"
  (declare (type u8 load width r addr))
  (let ((mb (rec-reg :membase)))
    (declare (type u8 mb))
    (rec-ppc
     (if (= load 1)
         (case width
           (8  (ppcw lbzx :rt r :ra mb :rb addr))
           (16 (ppcw lhzx :rt r :ra mb :rb addr))
           (32 (ppcw lwzx :rt r :ra mb :rb addr))
           (t  (ppcw ldx  :rt r :ra mb :rb addr)))
         (case width
           (8  (ppcw stbx :rs r :ra mb :rb addr))
           (16 (ppcw sthx :rs r :ra mb :rb addr))
           (32 (ppcw stwx :rs r :ra mb :rb addr))
           (t  (ppcw stdx :rs r :ra mb :rb addr))))))
  nil)

(defun rec-ppc-mem-le (load width r addr)
  "load (LOAD 1, zero-extended) or store WIDTH bits (8/16/32/64) of R at [membase + ADDR] byte-reversed (LE);
   uses 32-bit lwbrx/stwbrx pairs for 64-bit so PowerPC 970 (ISA 2.02, qemu-ppc64 -cpu 970, no ldbrx/stdbrx)
   runs it too (Cell PPU supports both ldbrx and stdbrx natively; probed on real PS3 silicon, 2026-12-22)"
  (declare (type u8 load width r addr))
  (let ((mb (rec-reg :membase)))
    (declare (type u8 mb))
    (if (= width 64)
        (if (= load 1)
            (progn
              (rec-ppc (ppcw add :rt +ppc-ip0+ :ra mb :rb addr))
              (rec-ppc (ppcw lwbrx :rt r :ra 0 :rb +ppc-ip0+))
              (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si 4))
              (rec-ppc (ppcw lwbrx :rt +ppc-ip1+ :ra 0 :rb +ppc-ip0+))
              (rec-ppc (ppcw rldimi :rs +ppc-ip1+ :ra r :sh 0 :sh5 1 :mb 0 :rc 0)))
            (progn
              (rec-ppc (ppcw add :rt +ppc-ip0+ :ra mb :rb addr))
              (rec-ppc (ppcw stwbrx :rs r :ra 0 :rb +ppc-ip0+))
              (rec-ppc-srdi +ppc-ip1+ r 32)
              (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si 4))
              (rec-ppc (ppcw stwbrx :rs +ppc-ip1+ :ra 0 :rb +ppc-ip0+))))
        (rec-ppc
         (if (= load 1)
             (case width
               (8  (ppcw lbzx  :rt r :ra mb :rb addr))
               (16 (ppcw lhbrx :rt r :ra mb :rb addr))
               (t  (ppcw lwbrx :rt r :ra mb :rb addr)))
             (case width
               (8  (ppcw stbx   :rs r :ra mb :rb addr))
               (16 (ppcw sthbrx :rs r :ra mb :rb addr))
               (t  (ppcw stwbrx :rs r :ra mb :rb addr)))))))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-space-wide-access-forms (bits &optional fastmem)
    "PPC64 wide-space memory access helper expanded by space.lisp's DEFINE-REC-WIDE-SPACE"
    (declare (ignore bits fastmem))
    '(defun rec-ppc-space (load width r addr)
       "load (LOAD 1) or store WIDTH bits of register R at [membase + ADDR]"
       (declare (type u8 load width r addr))
       (rec-ppc-mem load width r addr))))

;;; ---- branches inside the block ----------------------------------------------------------------------

(defun rec-emit-jmp (target)
  "unconditional jump to TARGET offset in *rec-code*"
  (declare (type u32 target))
  (rec-ppc-b (wrap 64 (- target *rec-pos*)) 0))

(defun rec-ppc-branch-overflow (p target opc)
  "say that a PPC64 branch displacement in REC-PATCH-REL32 is out of range (or not B/BC) and stop
   the run (an index past *rec-code*'s end: lowered code has no other error)"
  (declare (type u32 p target) (type u8 opc))
  (host-write-string "rec: PPC64 branch (opc ")
  (host-write-udec opc)
  (host-write-string ") at ")
  (host-write-hex p 8)
  (host-write-string " to ")
  (host-write-hex target 8)
  (host-write-string " is out of range")
  (host-newline)
  (setf (aref *rec-code* (+ (length *rec-code*) opc)) 0)
  nil)

(define-rec-reloc-patcher :ppc (isa.ppc:ppu-host-isa)
  :roles (:jump :cond-branch)
  :on-overflow (rec-ppc-branch-overflow p target (ldb (byte 6 26) w)))

(defun rec-ppc-branch-ok-p (opc p target)
  "1 when PPC64 B (opc 18) or BC (opc 16) at P reaches TARGET (derived from DEFABI-RELOCS + DEFINSN), else 0"
  (declare (type u8 opc) (type u32 p target))
  (let ((w opc))
    (declare (type u64 w))
    (let ((r (rec-aot-patch-branch (ash w 26) p target)))
      (declare (type u64 r))
      (if (= (ash r -32) 0) 1 0))))

(defmacro ppc-skip () '(rec-ppc-b 0 0))

;;; ---- the frame (derived from DEFABI: ppc64-elf 272 bytes, ppc64-elfv2 192 bytes) --------------------

(defmacro rec-ppc-emit-callee-saves (store-p)
  "emit STD (STORE-P true) or LD for every callee-saved register in DEFABI at its derived frame offset"
  (let* ((lay (ppc-frame))
         (base (getf lay :save-base))
         (step (getf lay :slot-bytes))
         (regs (getf lay :save-regs)))
    `(progn
       ,@(loop for r in regs
               for off from base by step
               collect (if store-p
                           `(rec-ppc (ppcw std :rs ,r :ra +ppc-sp+ :ds ,(ash off -2)))
                           `(rec-ppc (ppcw ld  :rt ,r :ra +ppc-sp+ :ds ,(ash off -2))))))))

(defun rec-emit-pops ()
  "restore callee-saved registers and LR, and release the ABI stack frame"
  (rec-ppc-emit-callee-saves nil)
  (rec-ppc (ppcw ld :rt +ppc-r0+ :ra +ppc-sp+ :ds +ppc-lr-restore-ds+))
  (rec-ppc (ppcw mtspr :rs +ppc-r0+ :spr +ppc-spr-lr+))
  (rec-ppc (ppcw addi :rt +ppc-sp+ :ra +ppc-sp+ :si +ppc-frame-size+))
  nil)

(defconstant +rec-chain-entry-off+ (rec-ppc-chain-entry-off)
  "inline byte offset from a chained PPC64 block's C entry to its post-prologue chain entry")

;; Shared out-of-line runtime stubs allocated once on single-threaded builds (host-rec-one-thread = 1,
;; e.g. LV2/CTIL_ONE_THREAD) via host-code-stub (never reset), initialized before the first chained block:
;;   *rec-ppc-prolog-stub*:   saves callee-saved frame + chain slot + sets ctx/membase (20-24 B call vs 96 B inline)
;;   *rec-ppc-fb-pos-stub*:   sets r5 = chain->total + ((r6 & 0xFF) - 1) then falls into *rec-ppc-fb-stub*
;;   *rec-ppc-fb-stub*:       ELFv1/ELFv2 C fallback step call + early-exit native count -> falls into epilogue
;;   *rec-ppc-epilogue-stub*: adds chain->total, restores r14..r31 + LR + frame, returns (12-16 B jump vs 104 B inline)
;; Multi-threaded builds (host-rec-one-thread = 0) keep inline frames with uniform +rec-chain-entry-off+ (96 B).
(declaim (type u64 *rec-ppc-prolog-stub* *rec-ppc-fb-pos-stub* *rec-ppc-fb-stub* *rec-ppc-epilogue-stub*)
         (type u32 *rec-ppc-chain-off* *rec-ppc-stub-fb-pos-off* *rec-ppc-stub-fb-off*
                   *rec-ppc-stub-epi-off* *rec-ppc-fb-rewind*)
         (type u8 *rec-ppc-stubs-tried*))
(define-tls *rec-ppc-prolog-stub* *rec-ppc-fb-pos-stub* *rec-ppc-fb-stub* *rec-ppc-epilogue-stub*
            *rec-ppc-chain-off* *rec-ppc-fb-rewind* *rec-ppc-stubs-tried*)
(defparameter *rec-ppc-prolog-stub* 0 "shared PPC64 chained prologue stub address (single-threaded), 0 inline")
(defparameter *rec-ppc-fb-pos-stub* 0 "shared PPC64 fallback+pos stub address (single-threaded), 0 inline")
(defparameter *rec-ppc-fb-stub* 0 "shared PPC64 fallback-call + early-exit stub address (single-threaded), 0 inline")
(defparameter *rec-ppc-epilogue-stub* 0 "shared PPC64 chained epilogue stub address (single-threaded), 0 inline")
(defparameter *rec-ppc-chain-off* +rec-chain-entry-off+ "active byte offset from C entry to chain entry")
(defparameter *rec-ppc-stub-fb-pos-off* 0 "byte offset of fallback+pos stub inside combined PPC64 runtime stub")
(defparameter *rec-ppc-stub-fb-off* 0 "byte offset of fallback stub inside combined PPC64 runtime stub")
(defparameter *rec-ppc-stub-epi-off* 0 "byte offset of epilogue stub inside combined PPC64 runtime stub")
(defparameter *rec-ppc-fb-rewind* 0 "nonzero *rec-pos* to rewind past inline fallback exit when fb-stub handled it")
(defparameter *rec-ppc-stubs-tried* 0 "1 once single-threaded runtime stubs were initialized or attempted")

(defun rec-ppc-emit-chain-epilogue ()
  "add chain->total to r3 (+ppc-ret0+) and zero-extend to 32 bits"
  (rec-ppc (ppcw ld :rt +ppc-ip0+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
  (rec-ppc (ppcw lwz :rt +ppc-ip1+ :ra +ppc-ip0+ :d 0))
  (rec-ppc (ppcw add :rt +ppc-ret0+ :ra +ppc-ret0+ :rb +ppc-ip1+))
  (rec-ppc-clrldi +ppc-ret0+ +ppc-ret0+ 32)
  nil)

(defun rec-ppc-emit-prolog-call (stub-addr)
  "emit compact chained-block C prologue calling STUB-ADDR (r3=ctx, r4=mem, r5=chain -> returns to chain entry)"
  (declare (type u64 stub-addr))
  (rec-ppc (ppcw mfspr :rt +ppc-r0+ :spr +ppc-spr-lr+))
  (rec-ppc (ppcw std :rs +ppc-r0+ :ra +ppc-sp+ :ds (ash +ppc-lr-caller-off+ -2)))
  (rec-mov-imm +ppc-ip0+ stub-addr)
  (rec-ppc (ppcw mtspr :rs +ppc-ip0+ :spr +ppc-spr-ctr+))
  (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 1))
  nil)

(defun rec-ppc-runtime-stubs-write ()
  "write combined shared PPC64 runtime stubs (prolog_stub, fb_stub, epilogue_stub) into *rec-code* from 0 -> len"
  (setq *rec-pos* 0)
  ;; 1. Shared chained prologue body: caller already saved LR at +ppc-lr-caller-off+(r1) and invoked via bctrl
  (rec-ppc (ppcw stdu :rs +ppc-sp+ :ra +ppc-sp+ :ds +ppc-frame-neg-ds+))
  (rec-ppc-emit-callee-saves t)
  (rec-ppc (ppcw std :rs +ppc-a2+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
  (rec-mov (rec-reg :context) +ppc-a0+)
  (rec-mov (rec-reg :membase) +ppc-a1+)
  (rec-ppc (ppcw bclr :bo 20 :bi 0 :bh 0 :lk 0))
  ;; 2a. Shared fallback-call with chain-pos: r5 = chain->total + ((r6 & #xFF) - 1), falls into 2b
  (setq *rec-ppc-stub-fb-pos-off* *rec-pos*)
  (rec-ppc (ppcw ld :rt +ppc-a2+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
  (rec-ppc (ppcw lwz :rt +ppc-a2+ :ra +ppc-a2+ :d 0))
  (rec-ppc (ppcw andi. :rs +ppc-t2+ :ra +ppc-ip0+ :ui #xFF))
  (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si (ldb (byte 16 0) -1)))
  (rec-ppc (ppcw add :rt +ppc-a2+ :ra +ppc-a2+ :rb +ppc-ip0+))
  ;; 2b. Shared fallback-call + early-exit stub:
  ;;    in: r4=insn, [r5=pos], r6=(nb<<8)|(i+1), r12=C step entry/OPD, r23=ctx, LR=return to rec-load-hot
  (setq *rec-ppc-stub-fb-off* *rec-pos*)
  (rec-ppc (ppcw mfspr :rt +ppc-r0+ :spr +ppc-spr-lr+))
  (rec-ppc (ppcw std :rs +ppc-r0+ :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))
  (rec-ppc (ppcw std :rs +ppc-t2+ :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))
  (rec-mov +ppc-a0+ (rec-reg :context))
  (rec-ppc (ppcw std :rs +ppc-toc+ :ra +ppc-sp+ :ds (ash +ppc-toc-save-slot+ -2)))
  (rec-ppc-call-target)
  (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 1))
  (rec-ppc (ppcw ld :rt +ppc-toc+ :ra +ppc-sp+ :ds (ash +ppc-toc-save-slot+ -2)))
  (rec-ppc (ppcw andi. :rs +ppc-ret0+ :ra +ppc-ip0+ :ui #xFF))
  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
  (let ((early *rec-pos*))
    (declare (type u32 early))
    (rec-ppc (ppcw ld :rt +ppc-r0+ :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))
    (rec-ppc (ppcw mtspr :rs +ppc-r0+ :spr +ppc-spr-lr+))
    (rec-ppc (ppcw bclr :bo 20 :bi 0 :bh 0 :lk 0))
    (rec-patch-rel32 early))
  ;; Early exit: credit chain->native += (r6 >> 8), set r3 = (r6 & 0xFF), fall into epilogue_stub
  (rec-ppc (ppcw ld :rt +ppc-t2+ :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))
  (rec-ppc-srdi +ppc-ip0+ +ppc-t2+ 8)
  (rec-ppc (ppcw ld :rt +ppc-t3+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
  (rec-ppc (ppcw lwz :rt +ppc-ip1+ :ra +ppc-t3+ :d 16))
  (rec-ppc (ppcw add :rt +ppc-ip1+ :ra +ppc-ip1+ :rb +ppc-ip0+))
  (rec-ppc (ppcw stw :rs +ppc-ip1+ :ra +ppc-t3+ :d 16))
  (rec-ppc (ppcw andi. :rs +ppc-t2+ :ra +ppc-ret0+ :ui #xFF))
  ;; 3. Shared chained epilogue body: r3 = final count -> adds chain->total, restores frame & returns to C
  (setq *rec-ppc-stub-epi-off* *rec-pos*)
  (rec-ppc-emit-chain-epilogue)
  (rec-emit-pops)
  (rec-ppc (ppcw bclr :bo 20 :bi 0 :bh 0 :lk 0))
  *rec-pos*)

(defun rec-ppc-stubs-init-one-thread ()
  "materialize shared PPC64 runtime stubs once on single-threaded builds (*rec-code* free)"
  (let* ((len (rec-ppc-runtime-stubs-write))
         (base (host-code-stub *rec-code* len)))
    (declare (type u32 len) (type u64 base))
    (setq *rec-pos* 0)
    (when (> base 1)
      (setq *rec-ppc-prolog-stub* base
            *rec-ppc-fb-pos-stub* (+ base *rec-ppc-stub-fb-pos-off*)
            *rec-ppc-fb-stub* (+ base *rec-ppc-stub-fb-off*)
            *rec-ppc-epilogue-stub* (+ base *rec-ppc-stub-epi-off*))
      (rec-ppc-emit-prolog-call base)
      (setq *rec-ppc-chain-off* *rec-pos* *rec-pos* 0))
    (setq *rec-ppc-stubs-tried* 1))
  nil)

(define-rec-fixed-frame
  :a0 +ppc-a0+ :a1 +ppc-a1+
  :pre-prologue (progn
                  (when (and (= *rec-chain* 1) (= *rec-aot* 0) (= *rec-ppc-stubs-tried* 0)
                             (= (host-rec-one-thread) 1))
                    (rec-ppc-stubs-init-one-thread))
                  (setq *rec-ppc-fb-rewind* 0))
  :alt-epilogue (if (and (= *rec-chain* 1) (= *rec-aot* 0) (/= *rec-ppc-epilogue-stub* 0))
                    (progn
                      (rec-mov-imm +ppc-ip0+ *rec-ppc-epilogue-stub*)
                      (rec-ppc (ppcw mtspr :rs +ppc-ip0+ :spr +ppc-spr-ctr+))
                      (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 0)))
                    (progn
                      (when (= *rec-chain* 1) (rec-ppc-emit-chain-epilogue))
                      (rec-emit-pops)
                      (rec-ppc (ppcw bclr :bo 20 :bi 0 :bh 0 :lk 0))))
  :alt-prologue (if (and (= *rec-chain* 1) (= *rec-aot* 0) (/= *rec-ppc-prolog-stub* 0))
                    (rec-ppc-emit-prolog-call *rec-ppc-prolog-stub*)
                    (progn
                      (rec-ppc (ppcw mfspr :rt +ppc-r0+ :spr +ppc-spr-lr+))
                      (rec-ppc (ppcw std :rs +ppc-r0+ :ra +ppc-sp+ :ds (ash +ppc-lr-caller-off+ -2)))
                      (rec-ppc (ppcw stdu :rs +ppc-sp+ :ra +ppc-sp+ :ds +ppc-frame-neg-ds+))
                      (rec-ppc-emit-callee-saves t)
                      (when (= *rec-chain* 1)
                        (rec-ppc (ppcw std :rs +ppc-a2+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2))))
                      (rec-mov (rec-reg :context) +ppc-a0+)
                      (rec-mov (rec-reg :membase) +ppc-a1+))))

;;; ---- direct block-to-block linking, cell repatch, and table probe -----------------------------------

(define-rec-cell-repatch 20 +ppc-t3+ rec-ppc-imm64-fixed)

(defun rec-ppc-add-imm (r v sub)
  "R += V (or -= V when SUB = 1), eliding 0 and using 1-insn ADDI when signed 16-bit else ip1 + ADD"
  (declare (type u8 r sub) (type u32 v))
  (unless (= v 0)
    (let ((d (if (= sub 1) (wrap 64 (- (wrap 64 v))) (wrap 64 v))))
      (declare (type u64 d))
      (if (and (>= (sext 64 d) -32768) (<= (sext 64 d) 32767))
          (rec-ppc (ppcw addi :rt r :ra r :si (ldb (byte 16 0) d)))
          (progn
            (rec-mov-imm +ppc-ip1+ d)
            (rec-ppc (ppcw add :rt r :ra r :rb +ppc-ip1+))))))
  nil)

(defun rec-ppc-record-add (base off v sub)
  "add V (or subtract when SUB is 1) to the u32 chain record field at [BASE + OFF] (clobbers ip0/ip1)"
  (declare (type u8 base sub) (type u32 off v))
  (rec-ppc (ppcw lwz :rt +ppc-ip0+ :ra base :d off))
  (rec-ppc-add-imm +ppc-ip0+ v sub)
  (rec-ppc (ppcw stw :rs +ppc-ip0+ :ra base :d off))
  nil)

(defmacro ppc-link-epoch-page (off)
  `(progn
     (rec-ppc (ppcw lbz :rt +ppc-t6+ :ra +ppc-t3+ :d ,off))
     (rec-ppc-sldi +ppc-t6+ +ppc-t6+ 3)
     (rec-ppc (ppcw ldx :rt +ppc-t6+ :ra +ppc-t5+ :rb +ppc-t6+))
     (rec-ppc (ppcw cmpl :bf 0 :l 1 :ra +ppc-ip1+ :rb +ppc-t6+))
     (rec-ppc-bc +ppc-bo-true+ +ppc-bi-lt+ 0)
     *rec-pos*))

(define-rec-probe-stub
  :ctx rec-ppc-ctx :key +ppc-t4+ :tbl +ppc-t5+
  :ibtc-probe (let ((ibtc-miss0 0) (ibtc-miss1 0) (ibtc-miss2 0)
                    (sh-idx (logand (- 64 shift) 63)))
                (declare (type u32 ibtc-miss0 ibtc-miss1 ibtc-miss2) (type u8 sh-idx))
                (when (> shift 0)
                  (rec-ppc (ppcw andi. :rs +ppc-t4+ :ra +ppc-ip0+ :ui (- (ash 1 shift) 1)))
                  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                  (setq ibtc-miss0 *rec-pos*))
                ;; r5 (+ppc-a2+) = want_tag = pc >> (shift + 11); r4 (+ppc-a1+) = ((pc >> shift) & 2047) << 3
                (rec-ppc-srdi +ppc-a2+ +ppc-t4+ (+ shift 11))
                (rec-ppc (ppcw rldicl :rs +ppc-t4+ :ra +ppc-a1+
                                      :sh (logand sh-idx 31) :sh5 (ldb (byte 1 5) sh-idx) :mb (ppc-md6 53)))
                (rec-ppc-sldi +ppc-a1+ +ppc-a1+ 3)
                (rec-mov-imm +ppc-t5+ ibtc)
                (rec-ppc (ppcw ldx :rt +ppc-ip0+ :ra +ppc-t5+ :rb +ppc-a1+))
                (rec-ppc-srdi +ppc-ip1+ +ppc-ip0+ 36)
                (rec-ppc (ppcw cmp :bf 0 :l 1 :ra +ppc-ip1+ :rb +ppc-a2+))
                (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                (setq ibtc-miss1 *rec-pos*)
                (rec-ppc (ppcw andi. :rs +ppc-ip0+ :ra +ppc-ip1+ :ui #x7F))
                (rec-ppc (ppcw addi :rt +ppc-ip1+ :ra +ppc-ip1+ :si (ldb (byte 16 0) -1)))
                (rec-ppc (ppcw lwz :rt +ppc-t5+ :ra +ppc-t2+ :d 4))
                (rec-ppc (ppcw cmpl :bf 0 :l 0 :ra +ppc-ip1+ :rb +ppc-t5+))
                (rec-ppc-bc +ppc-bo-false+ +ppc-bi-lt+ 0)
                (setq ibtc-miss2 *rec-pos*)
                ;; IBTC hit: entry = (packed >> 7) & #x1FFFFFFF in 1 rldicl (rotl 57, mb 35)
                (rec-ppc (ppcw rldicl :rs +ppc-ip0+ :ra +ppc-ip0+
                                      :sh (logand 57 31) :sh5 (ldb (byte 1 5) 57) :mb (ppc-md6 35)))
                (rec-mov-imm +ppc-t5+ base)
                (rec-ppc (ppcw add :rt +ppc-ip0+ :ra +ppc-t5+ :rb +ppc-ip0+))
                (rec-ppc (ppcw lwz :rt +ppc-t5+ :ra +ppc-t2+ :d 36))
                (rec-ppc (ppcw addi :rt +ppc-t5+ :ra +ppc-t5+ :si 1))
                (rec-ppc (ppcw stw :rs +ppc-t5+ :ra +ppc-t2+ :d 36))
                (rec-ppc (ppcw bclr :bo 20 :bi 0 :bh 0 :lk 0))
                (unless (= ibtc-miss0 0) (rec-patch-rel32 ibtc-miss0))
                (rec-patch-rel32 ibtc-miss1)
                (rec-patch-rel32 ibtc-miss2))
  :shr-key (if (= shift 0)
               (rec-mov +ppc-a1+ +ppc-t4+)
               (rec-ppc-srdi +ppc-a1+ +ppc-t4+ shift))
  :mul (rec-ppc (ppcw mulld :rt +ppc-a1+ :ra +ppc-a1+ :rb +ppc-t5+))
  :shr-slot (rec-ppc-srdi +ppc-a1+ +ppc-a1+ (- 64 bits))
  :add1-key (rec-ppc (ppcw addi :rt +ppc-t4+ :ra +ppc-t4+ :si 1))
  :load-tag-acq (progn
                  (rec-ppc-sldi +ppc-t6+ +ppc-a1+ 3)
                  (rec-ppc (ppcw ldx :rt +ppc-ip1+ :ra +ppc-t5+ :rb +ppc-t6+))
                  (when (= (host-rec-one-thread) 0)
                    (rec-ppc-lwsync)))
  :beq-tag (progn
             (rec-ppc (ppcw cmp :bf 0 :l 1 :ra +ppc-ip1+ :rb +ppc-t4+))
             (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
             *rec-pos*)
  :bez-tag (progn
             (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip1+ :si 0))
             (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
             *rec-pos*)
  :next-slot (progn
               (rec-ppc (ppcw addi :rt +ppc-a1+ :ra +ppc-a1+ :si 1))
               (rec-mov-imm +ppc-t6+ (- (ash 1 bits) 1))
               (rec-ppc (ppcw and :rs +ppc-a1+ :ra +ppc-a1+ :rb +ppc-t6+)))
  :jmp (rec-emit-jmp loop)
  :load-u8 (rec-ppc (ppcw lbzx :rt +ppc-ip1+ :ra +ppc-t5+ :rb +ppc-a1+))
  :bnz-u8 (progn
            (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip1+ :si 0))
            (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
            *rec-pos*)
  :sub1-u32 (rec-ppc (ppcw addi :rt +ppc-ip1+ :ra +ppc-ip1+ :si (ldb (byte 16 0) -1)))
  :load-left (rec-ppc (ppcw lwz :rt +ppc-t5+ :ra +ppc-t2+ :d 4))
  :bgeu-u32 (progn
              (rec-ppc (ppcw cmpl :bf 0 :l 0 :ra +ppc-ip1+ :rb +ppc-t5+))
              (rec-ppc-bc +ppc-bo-false+ +ppc-bi-lt+ 0)
              *rec-pos*)
  :load-entry (progn
                (rec-ppc-sldi +ppc-t6+ +ppc-a1+ 2)
                (rec-ppc (ppcw lwzx :rt +ppc-ip0+ :ra +ppc-t5+ :rb +ppc-t6+)))
  :ibtc-fill (let ((skip-fill0 0) (skip-fill1 0) (skip-fill2 0)
                   (sh-idx (logand (- 64 shift) 63)))
               (declare (type u32 skip-fill0 skip-fill1 skip-fill2) (type u8 sh-idx))
               (rec-ppc-srdi +ppc-a2+ +ppc-ip0+ 29)
               (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-a2+ :si 0))
               (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
               (setq skip-fill1 *rec-pos*)
               (rec-ppc (ppcw addi :rt +ppc-a0+ :ra +ppc-t4+ :si (ldb (byte 16 0) -1)))
               (when (> shift 0)
                 (rec-ppc (ppcw andi. :rs +ppc-a0+ :ra +ppc-a2+ :ui (- (ash 1 shift) 1)))
                 (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                 (setq skip-fill0 *rec-pos*))
               (rec-ppc-srdi +ppc-a2+ +ppc-a0+ (+ shift 11))
               (rec-ppc-srdi +ppc-t6+ +ppc-a2+ 28)
               (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-t6+ :si 0))
               (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
               (setq skip-fill2 *rec-pos*)
               (rec-ppc (ppcw rldicl :rs +ppc-a0+ :ra +ppc-a1+
                                     :sh (logand sh-idx 31) :sh5 (ldb (byte 1 5) sh-idx) :mb (ppc-md6 53)))
               (rec-ppc-sldi +ppc-a1+ +ppc-a1+ 3)
               (rec-ppc (ppcw addi :rt +ppc-t6+ :ra +ppc-ip1+ :si 1))
               (rec-ppc-sldi +ppc-a2+ +ppc-a2+ 36)
               (rec-ppc (ppcw or :rs +ppc-t6+ :ra +ppc-t6+ :rb +ppc-a2+))
               (rec-ppc-sldi +ppc-a2+ +ppc-ip0+ 7)
               (rec-ppc (ppcw or :rs +ppc-t6+ :ra +ppc-t6+ :rb +ppc-a2+))
               (rec-mov-imm +ppc-t5+ ibtc)
               (rec-ppc (ppcw stdx :rs +ppc-t6+ :ra +ppc-t5+ :rb +ppc-a1+))
               (unless (= skip-fill0 0) (rec-patch-rel32 skip-fill0))
               (rec-patch-rel32 skip-fill1)
               (rec-patch-rel32 skip-fill2))
  :add-base (rec-ppc (ppcw add :rt +ppc-ip0+ :ra +ppc-t5+ :rb +ppc-ip0+))
  :inc-probed (progn
                (rec-ppc (ppcw lwz :rt +ppc-t5+ :ra +ppc-t2+ :d 36))
                (rec-ppc (ppcw addi :rt +ppc-t5+ :ra +ppc-t5+ :si 1))
                (rec-ppc (ppcw stw :rs +ppc-t5+ :ra +ppc-t2+ :d 36)))
  :zero-ret (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si 0))
  :ret-insn (rec-ppc (ppcw bclr :bo 20 :bi 0 :bh 0 :lk 0)))

(defun rec-probe-stub-write ()
  "table probe stub (with L1 IBTC *rec-ibtc*) in *rec-code* from 0 -> its length"
  (rec-probe-stub-write-at (host-rec-tags-at *rec-tag*) (host-rec-entries-at *rec-entry*)
                           (host-rec-bytes-at *rec-len*) (host-rec-bytes-at *rec-hook*) (host-code-base)
                           (rec-slot-shift) +rec-slot-bits+ (host-rec-ibtc-at *rec-ibtc*)))

(define-rec-link-helpers)

(defun rec-emit-link-probe (hit)
  "call PPC64 table probe stub; jump to HIT if entry in ip0 (+ppc-ip0+) is nonzero"
  (declare (type u32 hit))
  (if (/= *rec-blk-key-hi* 0)
      (progn
        (rec-ppc-ctx (if (= *rec-pc-bytes* 8) 8 4) 1 +ppc-t4+ (rec-pc-off))
        (rec-mov-imm +ppc-ip0+ *rec-blk-key-hi*)
        (rec-ppc (ppcw or :rs +ppc-t4+ :ra +ppc-t4+ :rb +ppc-ip0+))
        (rec-mov-imm +ppc-ip0+ (+ *rec-probe-stub* *rec-probe-stub-keyed-off*)))
      (rec-mov-imm +ppc-ip0+ *rec-probe-stub*))
  (rec-ppc (ppcw mtspr :rs +ppc-ip0+ :spr +ppc-spr-ctr+))
  (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 1))
  (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip0+ :si 0))
  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ (wrap 64 (- hit *rec-pos*)))
  nil)

(defun rec-emit-end-pc-keep (r)
  "keep 32-bit guest PC in +ppc-t4+ so rec-emit-link skips reloading [ctx + pc] (avoids PPU LHS stall)"
  (declare (type u8 r))
  (when (= *rec-pc-bytes* 4)
    (rec-mov +ppc-t4+ r)
    (setq *rec-pc-preloaded* 1))
  nil)

(defun rec-emit-br-keep (r)
  "keep zero-extended 32-bit branch condition or register target in +ppc-a0+ (r3) across the delay slot so
   rec-emit-branch-select skips reloading [ctx + nnpc] (eliminates a Cell PPU Load-Hit-Store stall)"
  (declare (type u8 r))
  (rec-mov-u32 +ppc-a0+ r)
  (setq *rec-br-kept* 1)
  nil)

(defun rec-emit-link (n cost)
  "PPC64 linked block exit (2-way inline cache, direct post-prologue chain jump, optional table probe):
   r5 (+ppc-a2+) = updated chain->left, r6 (+ppc-t2+) = chain record, r7 (+ppc-t3+) = cell,
   r8 (+ppc-t4+) = guest PC, r11 (+ppc-ip0+) = target entry"
  (declare (type u32 n cost))
  (emit-rec-two-way-link
    :begin (progn
             ;; Interleave loads/adds/stores for total(0), left(4), native(16) and keep updated left in +ppc-a2+
             ;; so :test-short compares directly without reloading 4(r6) (eliminates PPU load-to-use and LHS stalls).
             (rec-ppc (ppcw ld :rt +ppc-t2+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
             (rec-ppc (ppcw lwz :rt +ppc-ip0+ :ra +ppc-t2+ :d 0))
             (rec-ppc (ppcw lwz :rt +ppc-a2+  :ra +ppc-t2+ :d 4))
             (when (/= *rec-native-before* 0)
               (rec-ppc (ppcw lwz :rt +ppc-t5+ :ra +ppc-t2+ :d 16)))
             (rec-ppc-add-imm +ppc-ip0+ n 0)
             (rec-ppc-add-imm +ppc-a2+ cost 1)
             (when (/= *rec-native-before* 0)
               (rec-ppc-add-imm +ppc-t5+ *rec-native-before* 0))
             (rec-ppc (ppcw stw :rs +ppc-ip0+ :ra +ppc-t2+ :d 0))
             (rec-ppc (ppcw stw :rs +ppc-a2+  :ra +ppc-t2+ :d 4))
             (when (/= *rec-native-before* 0)
               (rec-ppc (ppcw stw :rs +ppc-t5+ :ra +ppc-t2+ :d 16))))
    :zero-ret (rec-ppc (ppcw addi :rt +ppc-a0+ :ra 0 :si 0))
    :load-cell (rec-ppc-imm64-fixed +ppc-t3+ (host-code-link-at *rec-cell-now*))
    :guard-byte (progn
                  (rec-ppc-ctx 1 1 +ppc-ip0+ *rec-chain-guard*)
                  (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip0+ :si 0))
                  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                  *rec-pos*)
    :step-inst (progn
                 (rec-ppc (ppcw lwz :rt +ppc-ip0+ :ra +ppc-t2+ :d 40))
                 (rec-ppc-sldi +ppc-ip0+ +ppc-ip0+ (if (= *rec-link-ways* 2) 6 5))
                 (rec-ppc (ppcw add :rt +ppc-t3+ :ra +ppc-t3+ :rb +ppc-ip0+)))
    :load-pc (progn
               (unless (= *rec-pc-preloaded* 1)
                 (rec-ppc-ctx (if (= *rec-pc-bytes* 8) 8 4) 1 +ppc-t4+ (rec-pc-off)))
               (when (>= *rec-link-ctx-off* 0)
                 (rec-ppc-ctx 8 1 +ppc-ip0+ *rec-link-ctx-off*)
                 (rec-ppc (ppcw xor :rs +ppc-t4+ :ra +ppc-t4+ :rb +ppc-ip0+))))
    :load-entry-zero (progn
                       (rec-ppc (ppcw ld :rt +ppc-ip0+ :ra +ppc-t3+ :ds 0))
                       (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip0+ :si 0))
                       (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
                       *rec-pos*)
    :test-key (progn
                (rec-ppc (ppcw ld :rt +ppc-ip1+ :ra +ppc-t3+ :ds 2))
                (rec-ppc (ppcw cmp :bf 0 :l 1 :ra +ppc-ip1+ :rb +ppc-t4+))
                (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                *rec-pos*)
    :epoch-prep (progn
                  (rec-ppc (ppcw ld :rt +ppc-ip1+ :ra +ppc-t3+ :ds 6))
                  (rec-ppc (ppcw ld :rt +ppc-t5+ :ra +ppc-t2+ :ds 12)))
    :epoch-page ppc-link-epoch-page
    :test-short (progn
                  (rec-ppc (ppcw lwz :rt +ppc-ip1+ :ra +ppc-t3+ :d 16))
                  (rec-ppc (ppcw cmpl :bf 0 :l 0 :ra +ppc-a2+ :rb +ppc-ip1+))
                  (rec-ppc-bc +ppc-bo-true+ +ppc-bi-lt+ 0)
                  *rec-pos*)
    :emit-hit (progn
                (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si *rec-ppc-chain-off*))
                (rec-ppc (ppcw mtspr :rs +ppc-ip0+ :spr +ppc-spr-ctr+))
                (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 0)))
    :advance-way1 (rec-ppc (ppcw addi :rt +ppc-t3+ :ra +ppc-t3+ :si 32))
    :store-missed (rec-ppc (ppcw std :rs +ppc-t3+ :ra +ppc-t2+ :ds 2))
    :probe (rec-emit-link-probe hit))
  (setq *rec-pc-preloaded* 0)
  nil)

;;; ---- scalar host protocol, exits, traps, seeds and calls --------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-host-fp-reset-word () 0)
  (defun rec-host-fp-mode-entry-bytes () 0))
(defun rec-fp-reset-word () 0)
(defun rec-fp-mode-load (word) (declare (type u32 word) (ignore word)) nil)

(defun rec-vtrap-check (r)
  "branch (+/-32 MiB via branch-around-B) to fallback when any bit of 128-bit VMX register R is nonzero -> patch pos"
  (declare (type u8 r))
  (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si +ppc-vscratch-slot+))
  (rec-ppc (ppcw stvx :vd r :ra +ppc-sp+ :rb +ppc-ip0+))
  (rec-ppc (ppcw ld :rt +ppc-ip0+ :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))
  (rec-ppc (ppcw ld :rt +ppc-ip1+ :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))
  (rec-ppc (ppcw or :rs +ppc-ip0+ :ra +ppc-ip0+ :rb +ppc-ip1+ :rc 0))
  (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip0+ :si 0))
  (rec-ppc-bc-long +ppc-bo-false+ +ppc-bi-eq+))
(define-rec-block-exit 3 ppc-skip)

(define-rec-scalar-ops
  :ctx rec-ppc-ctx :ip0 +ppc-ip0+ :ip1 +ppc-ip1+
  :and32 (rec-ppc (ppcw and :rs +ppc-ip1+ :ra +ppc-ip1+ :rb +ppc-ip0+))
  :or32 (rec-ppc (ppcw or :rs +ppc-ip1+ :ra +ppc-ip1+ :rb +ppc-ip0+))
  :seed-zero (progn (rec-ppc (ppcw and :rs +ppc-ip1+ :ra +ppc-ip1+ :rb +ppc-ip0+))
                    (rec-ppc (ppcw cmpi :bf 0 :l 0 :ra +ppc-ip1+ :si 0))
                    (rec-ppc-bc-long +ppc-bo-false+ +ppc-bi-eq+))
  :seed-nonzero (progn (rec-ppc (ppcw and :rs +ppc-ip1+ :ra +ppc-ip1+ :rb +ppc-ip0+))
                       (when (/= expect mask) (rec-mov-imm +ppc-ip0+ expect))
                       (rec-ppc (ppcw cmp :bf 0 :l 0 :ra +ppc-ip1+ :rb +ppc-ip0+))
                       (rec-ppc-bc-long +ppc-bo-false+ +ppc-bi-eq+)))

(defun rec-trap-check (r)
  "branch (+/-32 MiB via branch-around-B) to fallback when low 32 bits of R /= 0 -> patch pos"
  (declare (type u8 r))
  (rec-ppc (ppcw cmpi :bf 0 :l 0 :ra r :si 0))
  (rec-ppc-bc-long +ppc-bo-false+ +ppc-bi-eq+))

(defun rec-cond-skip (r)
  "branch (+/-32 MiB via branch-around-B) past instruction body when low 32 bits of R = 0 -> patch pos"
  (declare (type u8 r))
  (rec-ppc (ppcw cmpi :bf 0 :l 0 :ra r :si 0))
  (rec-ppc-bc-long +ppc-bo-true+ +ppc-bi-eq+))

;;; ---- addresses, branches and memory of a guest with delay slots (mips.lisp) ---------------------------

(defun rec-mov-u32 (dst src)
  "DST = SRC's low 32 bits, zero-extended"
  (declare (type u8 dst src))
  (rec-ppc-clrldi dst src 32))

(defun rec-ppc-lowbit32 (m)
  "lowest set bit of nonzero u32 M"
  (declare (type u32 m))
  (logand m (wrap 32 (- m))))

(defun rec-ppc-contig32-p (m)
  "true when nonzero u32 M is a single contiguous run of 1-bits"
  (declare (type u32 m))
  (and (/= m 0)
       (= (logand (wrap 32 (+ m (rec-ppc-lowbit32 m))) m) 0)))

(defun rec-emit-mask-u32 (dst src mask)
  "DST = SRC & MASK, zero-extended to 64 bits: 1 word (li / clrldi / rlwinm) for any contiguous 32-bit
   1-run, 2 words (rlwinm + clrldi) for a wrapped 1-run such as #xDFFFFFFF, else mov-imm + and"
  (declare (type u8 dst src) (type u32 mask))
  (cond
    ((= mask 0)
     (rec-ppc (ppcw addi :rt dst :ra 0 :si 0)))
    ((= mask #xFFFFFFFF)
     (rec-ppc-clrldi dst src 32))
    ((rec-ppc-contig32-p mask)
     (let* ((lo (- (integer-length (rec-ppc-lowbit32 mask)) 1))
            (hi (- (integer-length mask) 1))
            (mb (- 31 hi))
            (me (- 31 lo)))
       (declare (type u8 lo hi mb me))
       (rec-ppc (ppcw rlwinm :rs src :ra dst :sh 0 :mb mb :me me :rc 0))))
    ((rec-ppc-contig32-p (logxor mask #xFFFFFFFF))
     (let* ((inv (logxor mask #xFFFFFFFF))
            (lo (- (integer-length (rec-ppc-lowbit32 inv)) 1))
            (hi (- (integer-length inv) 1))
            (mbz (- 31 hi))
            (mez (- 31 lo))
            (mb (logand (+ mez 1) 31))
            (me (logand (- mbz 1) 31)))
       (declare (type u32 inv) (type u8 lo hi mbz mez mb me))
       (rec-ppc (ppcw rlwinm :rs src :ra dst :sh 0 :mb mb :me me :rc 0))
       (rec-ppc-clrldi dst dst 32)))
    (t
     (rec-mov-imm +ppc-ip0+ mask)
     (rec-ppc (ppcw and :rs src :ra dst :rb +ppc-ip0+))))
  nil)

(defun rec-ppc-sub-imm32 (dst src base in-place-zext)
  "DST = (u32)(SRC - BASE), zero-extended to 64 bits. When IN-PLACE-ZEXT = 1, SRC == DST is already
   zero-extended 32-bit so BASE = #x80000000 reduces to 1-word XORIS."
  (declare (type u8 dst src in-place-zext) (type u32 base))
  (cond
    ((= base 0)
     (unless (and (= in-place-zext 1) (= dst src))
       (rec-mov-u32 dst src)))
    ((and (= in-place-zext 1) (= dst src) (= base #x80000000))
     (rec-ppc (ppcw xoris :rs dst :ra dst :ui #x8000)))
    (t
     (let* ((neg (wrap 32 (- base)))
            (s (sext 32 neg)))
       (declare (type u32 neg) (type (signed-byte 32) s))
       (cond
         ((and (>= s -32768) (<= s 32767))
          (rec-ppc (ppcw addi :rt dst :ra src :si (ldb (byte 16 0) neg))))
         ((= (logand neg #xFFFF) 0)
          (rec-ppc (ppcw addis :rt dst :ra src :si (ldb (byte 16 16) neg))))
         (t
          (rec-mov-imm32 +ppc-ip0+ neg)
          (rec-ppc (ppcw add :rt dst :ra src :rb +ppc-ip0+))))
       (rec-mov-u32 dst dst))))
  nil)

(defun rec-emit-cmp-u32-branch (r imm cond)
  "branch out when R's low 32 bits, unsigned, stand to IMM as COND says (0: <, 1: >=, 2: >) -> patch pos"
  (declare (type u8 r cond) (type u32 imm))
  (if (< imm #x10000)
      (rec-ppc (ppcw cmpli :bf 0 :l 0 :ra r :ui imm))
      (progn
        (rec-mov-imm32 +ppc-ip0+ imm)
        (rec-ppc (ppcw cmpl :bf 0 :l 0 :ra r :rb +ppc-ip0+))))
  (case cond
    (0 (rec-ppc-bc +ppc-bo-true+ +ppc-bi-lt+ 0))
    (1 (rec-ppc-bc +ppc-bo-false+ +ppc-bi-lt+ 0))
    (t (rec-ppc-bc +ppc-bo-true+ +ppc-bi-gt+ 0)))
  *rec-pos*)

(defun rec-emit-sext32-guard (k0 k1)
  "branch out unless K0 holds a sign-extended 32-bit value (K1 clobbered) -> patch pos"
  (declare (type u8 k0 k1))
  (rec-ppc (ppcw extsw :rs k0 :ra k1))
  (rec-ppc (ppcw cmp :bf 0 :l 1 :ra k0 :rb k1))
  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
  *rec-pos*)

(defun rec-emit-test-u32-nz (r mask)
  "branch out when R & MASK is not 0 -> patch pos"
  (declare (type u8 r) (type u32 mask))
  (cond ((< mask #x10000)
         (rec-ppc (ppcw andi. :rs r :ra +ppc-ip1+ :ui mask)))
        ((= (logand mask #xFFFF) 0)
         (rec-ppc (ppcw andis. :rs r :ra +ppc-ip1+ :ui (ash mask -16))))
        (t
         (rec-mov-imm +ppc-ip1+ mask)
         (rec-ppc (ppcw and :rs r :ra +ppc-ip1+ :rb +ppc-ip1+ :rc 1))))
  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
  *rec-pos*)

(defun rec-emit-test-u32-z (r mask)
  "branch out when R & MASK is 0 -> patch pos"
  (declare (type u8 r) (type u32 mask))
  (cond ((< mask #x10000)
         (rec-ppc (ppcw andi. :rs r :ra +ppc-ip1+ :ui mask)))
        ((= (logand mask #xFFFF) 0)
         (rec-ppc (ppcw andis. :rs r :ra +ppc-ip1+ :ui (ash mask -16))))
        (t
         (rec-mov-imm +ppc-ip1+ mask)
         (rec-ppc (ppcw and :rs r :ra +ppc-ip1+ :rb +ppc-ip1+ :rc 1))))
  (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
  *rec-pos*)

(defun rec-emit-shl64-imm (dst src n)
  "DST = (u64)SRC << N (1 <= N <= 63)"
  (declare (type u8 dst src n))
  (rec-ppc-sldi dst src n)
  nil)

(defun rec-emit-shr64-imm (dst src n)
  "DST = (u64)SRC >> N logical (1 <= N <= 63)"
  (declare (type u8 dst src n))
  (rec-ppc-srdi dst src n)
  nil)

(defun rec-emit-or64 (dst a b)
  "DST = (u64)(A | B)"
  (declare (type u8 dst a b))
  (rec-ppc (ppcw or :rs a :ra dst :rb b))
  nil)

(defun rec-emit-add64 (dst a b)
  "DST = (u64)(A + B)"
  (declare (type u8 dst a b))
  (rec-ppc (ppcw add :rt dst :ra a :rb b))
  nil)

(defun rec-emit-u64-nz (r)
  "branch out when (u64)R != 0 -> patch pos"
  (declare (type u8 r))
  (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra r :si 0))
  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
  *rec-pos*)

(defun rec-emit-state-branch-zero (off width nz)
  "branch when the WIDTH-bit state slot at OFF is 0 (NZ 1: is not) -> patch pos"
  (declare (type u32 off) (type u8 width nz))
  (rec-ppc-ctx (rec-slot-bytes width) 1 +ppc-ip1+ off)
  (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip1+ :si 0))
  (rec-ppc-bc-long (if (= nz 1) +ppc-bo-false+ +ppc-bo-true+) +ppc-bi-eq+))

(defun rec-emit-end-pc-step (r bytes mask)
  "R = R + BYTES in 32 bits, and with MASK when it is not 0"
  (declare (type u8 r bytes) (type u32 mask))
  (rec-ppc (ppcw addi :rt r :ra r :si bytes))
  (rec-mov-u32 r r)
  (unless (= mask 0) (rec-emit-mask-u32 r r mask))
  nil)

(defun rec-emit-add-reg3 (dst a b width)
  (declare (type u8 dst a b width))
  (when (= width 32)
    (rec-ppc (ppcw add :rt dst :ra a :rb b))
    (rec-mov-u32 dst dst)
    t))

(defun rec-emit-stack-add (h off)
  "OFF is the guest's signed increment in a 32-bit word"
  (declare (type u8 h) (type u32 off))
  (let ((s (sext 32 off)))
    (declare (type (signed-byte 32) s))
    (if (and (>= s -32768) (<= s 32767))
        (rec-ppc (ppcw addi :rt h :ra h :si (logand s #xFFFF)))
        (progn (rec-mov-imm +ppc-ip0+ (wrap 64 s))
               (rec-ppc (ppcw add :rt h :ra h :rb +ppc-ip0+)))))
  nil)

(defun rec-emit-stack-access (h load width r off)
  "load (LOAD 1, zero-extended) or store WIDTH bits (8/16/32/64) of R at [H + OFF] (little-endian guest memory)"
  (declare (type u8 h load width r) (type (signed-byte 32) off))
  (cond
    ((= width 8)
     (if (and (>= off -32768) (<= off 32767))
         (rec-ppc (if (= load 1)
                      (ppcw lbz :rt r :ra h :d (logand off #xFFFF))
                      (ppcw stb :rs r :ra h :d (logand off #xFFFF))))
         (progn (rec-mov-imm +ppc-ip0+ (wrap 64 off))
                (rec-ppc (if (= load 1)
                             (ppcw lbzx :rt r :ra h :rb +ppc-ip0+)
                             (ppcw stbx :rs r :ra h :rb +ppc-ip0+))))))
    ((= width 64)
     (rec-mov-imm +ppc-ip0+ (wrap 64 off))
     (rec-ppc (ppcw add :rt +ppc-ip0+ :ra h :rb +ppc-ip0+))
     (if (= load 1)
         (progn
           (rec-ppc (ppcw lwbrx :rt r :ra 0 :rb +ppc-ip0+))
           (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si 4))
           (rec-ppc (ppcw lwbrx :rt +ppc-ip1+ :ra 0 :rb +ppc-ip0+))
           (rec-ppc (ppcw rldimi :rs +ppc-ip1+ :ra r :sh 0 :sh5 1 :mb 0 :rc 0)))
         (progn
           (rec-ppc (ppcw stwbrx :rs r :ra 0 :rb +ppc-ip0+))
           (rec-ppc-srdi +ppc-ip1+ r 32)
           (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si 4))
           (rec-ppc (ppcw stwbrx :rs +ppc-ip1+ :ra 0 :rb +ppc-ip0+)))))
    (t
     (if (= off 0)
         (rec-ppc (if (= load 1)
                      (if (= width 16)
                          (ppcw lhbrx :rt r :ra 0 :rb h)
                          (ppcw lwbrx :rt r :ra 0 :rb h))
                      (if (= width 16)
                          (ppcw sthbrx :rs r :ra 0 :rb h)
                          (ppcw stwbrx :rs r :ra 0 :rb h))))
         (progn
           (rec-mov-imm +ppc-ip0+ (wrap 64 off))
           (rec-ppc (if (= load 1)
                        (if (= width 16)
                            (ppcw lhbrx :rt r :ra h :rb +ppc-ip0+)
                            (ppcw lwbrx :rt r :ra h :rb +ppc-ip0+))
                        (if (= width 16)
                            (ppcw sthbrx :rs r :ra h :rb +ppc-ip0+)
                            (ppcw stwbrx :rs r :ra h :rb +ppc-ip0+))))))))
  nil)

(defun rec-emit-branch-select (r off target past indirect)
  "R = the pc after the slot: a register jump's (INDIRECT 1) in the slot at OFF, else TARGET when the condition there
   (0 or 1) holds and PAST when not, with no branch: PAST ^ ((TARGET ^ PAST) & -condition)"
  (declare (type u8 r indirect) (type u32 off target past))
  (if (= *rec-br-kept* 1)
      (if (= indirect 1)
          (rec-mov r +ppc-a0+)
          (rec-ppc (ppcw neg :rt +ppc-ip1+ :ra +ppc-a0+)))
      (progn
        (rec-ppc-ctx 4 1 r off)
        (when (= indirect 0)
          (rec-ppc (ppcw neg :rt +ppc-ip1+ :ra r)))))
  (when (= indirect 0)
    (rec-mov-imm +ppc-ip0+ (logxor target past))
    (rec-ppc (ppcw and :rs +ppc-ip0+ :ra +ppc-ip1+ :rb +ppc-ip1+))
    (rec-mov-imm r past)
    (rec-ppc (ppcw xor :rs r :ra r :rb +ppc-ip1+)))
  nil)

(defun rec-emit-ram-read (width k0 k1 high bswap)
  "K0 = the WIDTH bits of guest memory at the offset K1, zero-extended (WIDTH 128: the high half to the state slot at
   HIGH): a little-endian guest's, which this host reads byte-reversed, or (BSWAP 1) a big-endian one's"
  (declare (type u32 width high) (type u8 k0 k1 bswap))
  (flet ((mem (w r)
           (declare (type u8 w r))
           (if (= bswap 1) (rec-ppc-mem 1 w r k1) (rec-ppc-mem-le 1 w r k1))))
    (if (= width 128)
        (progn (mem 64 k0)
               (rec-ppc (ppcw addi :rt k1 :ra k1 :si 8))
               (mem 64 k1)
               (rec-state-out high 64 k1))
        (mem width k0)))
  nil)

(defun rec-emit-ram-write (width v k1 high bswap)
  "store the low WIDTH bits of V in guest memory at the offset K1 (WIDTH 128: V's 64, then the state slot's at HIGH):
   as a little-endian guest has them, byte-reversed here, or (BSWAP 1) as a big-endian one"
  (declare (type u32 width high) (type u8 v k1 bswap))
  (flet ((mem (w r)
           (declare (type u8 w r))
           (if (= bswap 1) (rec-ppc-mem 0 w r k1) (rec-ppc-mem-le 0 w r k1))))
    (if (= width 128)
        (progn (mem 64 v)
               (rec-ppc-ctx 8 1 v high)
               (rec-ppc (ppcw addi :rt k1 :ra k1 :si 8))
               (mem 64 v))
        (mem width v)))
  nil)

(defun rec-emit-window-access (store width r idx base bswap)
  "read (STORE 0) or write (STORE 1) WIDTH bits of R at [membase + (u32)(IDX + BASE)];
   BSWAP 1 = big-endian guest (native BE on PPC64), BSWAP 0 = little-endian guest (byte-reversed)"
  (declare (type u8 store r idx bswap) (type u32 width) (type (signed-byte 32) base))
  (let ((b (wrap 32 base)))
    (declare (type u32 b))
    (if (= b 0)
        (rec-mov-u32 +ppc-ip0+ idx)
        (progn (rec-mov-imm +ppc-ip0+ b)
               (rec-ppc (ppcw add :rt +ppc-ip0+ :ra idx :rb +ppc-ip0+))
               (rec-mov-u32 +ppc-ip0+ +ppc-ip0+))))
  (if (= bswap 1)
      (rec-ppc-mem (if (= store 1) 0 1) width r +ppc-ip0+)
      (rec-ppc-mem-le (if (= store 1) 0 1) width r +ppc-ip0+))
  nil)

;;; ---- state fields and calls ----------------------------------------------------------------------------

(defun rec-emit-entry-call (addr kind)
  "call C runtime entry ADDR: BL + NOP TOC slot in AOT mode, else an indirect call as the ABI has it: r2 saved in
   the frame's TOC slot, CTR from the pointer (REC-PPC-CALL-TARGET), BCTRL, r2 restored"
  (declare (type u64 addr) (type u8 kind))
  (setq *rec-br-kept* 0)
  (if (= *rec-aot* 1)
      (progn (rec-ppc-b 0 1)
             (rec-aot-note addr kind)
             (rec-ppc (ppcw ori :rs 0 :ra 0 :ui 0)))
      (progn (rec-ppc (ppcw std :rs +ppc-toc+ :ra +ppc-sp+ :ds (ash +ppc-toc-save-slot+ -2)))
             (rec-mov-imm +ppc-ip1+ addr)
             (rec-ppc-call-target)
             (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 1))
             (rec-ppc (ppcw ld :rt +ppc-toc+ :ra +ppc-sp+ :ds (ash +ppc-toc-save-slot+ -2)))))
  nil)

(define-rec-guest-guards
  :ctx rec-ppc-ctx :ip0 +ppc-ip0+ :acc +ppc-t5+ :tmp +ppc-t6+ :a0 +ppc-a0+ :a1 +ppc-a1+
  ;; Callers (rec-emit-range-guard / rec-emit-window-guard) zero-extend dst via rec-emit-mask-u32 before in-place sub
  :sub-imm32-in-place (rec-ppc-sub-imm32 dst dst base 1)
  :sub-imm32-copy (rec-ppc-sub-imm32 dst src base 0)
  :sub-imm32-gpr (unless (= base 0)
                   (rec-ppc-sub-imm32 +ppc-t6+ +ppc-t6+ base 0))
  :add-base-u32 (rec-ppc (ppcw add :rt h :ra base :rb +ppc-ip0+))
  :code-line-sub (rec-ppc-sub-imm32 k addr base 0)
  :code-line-shr (rec-ppc-srdi k k shift)
  :code-line-load-bnz (progn (rec-ppc (ppcw lbzx :rt +ppc-ip0+ :ra l :rb k))
                             (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip0+ :si 0))
                             (rec-ppc-bc-long +ppc-bo-false+ +ppc-bi-eq+))
  :stack-sub64 (rec-ppc (ppcw subf :rt k :ra membase :rb h))
  :stack-shr64 (rec-ppc-srdi k k shift)
  :stack-load-bnz (progn (rec-ppc (ppcw lbzx :rt +ppc-ip0+ :ra l :rb k))
                         (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ip0+ :si 0))
                         (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                         *rec-pos*)
  :xor64 (rec-ppc (ppcw xor :rs +ppc-t5+ :ra +ppc-t5+ :rb +ppc-t6+))
  :xor3 (rec-ppc (ppcw xor :rs a :ra dst :rb b))
  :or64 (rec-ppc (ppcw or :rs +ppc-t5+ :ra +ppc-t5+ :rb +ppc-t6+))
  :guard-finish (progn (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-t5+ :si 0))
                       (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                       *rec-pos*)
  :save-cell-chain (progn
                     (rec-ppc (ppcw stdu :rs +ppc-sp+ :ra +ppc-sp+ :ds +ppc-arg-frame-neg-ds+))
                     (rec-ppc (ppcw std :rs +ppc-t2+ :ra +ppc-sp+ :ds (ash +ppc-arg-save-base+ -2)))
                     (rec-ppc (ppcw std :rs +ppc-t3+ :ra +ppc-sp+ :ds (ash (+ +ppc-arg-save-base+ 8) -2))))
  :cell-index-shift (progn (rec-ppc (ppcw subf :rt +ppc-a1+ :ra +ppc-ip0+ :rb +ppc-t3+))
                           (rec-ppc-srdi +ppc-a1+ +ppc-a1+ 5))
  :restore-cell-chain (progn
                        (rec-ppc (ppcw ld :rt +ppc-t2+ :ra +ppc-sp+ :ds (ash +ppc-arg-save-base+ -2)))
                        (rec-ppc (ppcw ld :rt +ppc-t3+ :ra +ppc-sp+ :ds (ash (+ +ppc-arg-save-base+ 8) -2)))
                        (rec-ppc (ppcw addi :rt +ppc-sp+ :ra +ppc-sp+ :si +ppc-arg-frame-size+))
                        (rec-ppc (ppcw lwz :rt +ppc-a2+ :ra +ppc-t2+ :d 4))
                        (setq *rec-pc-preloaded* 0))
  :guard-call-bnz (progn (rec-ppc (ppcw rlwinm :rs +ppc-ret0+ :ra +ppc-ret0+ :sh 0 :mb 24 :me 31))
                         (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra +ppc-ret0+ :si 0))
                         (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                         *rec-pos*))

(defun rec-ppc-step-continues ()
  "branch past early exit if C bool return in r3 (low byte) is 0 -> patch pos (0 when fb-stub handled exit)"
  (if (/= *rec-ppc-fb-rewind* 0)
      0
      (progn
        (rec-ppc (ppcw andi. :rs +ppc-ret0+ :ra +ppc-ip0+ :ui #xFF))
        (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
        *rec-pos*)))

(defun rec-ppc-fb-patch (cont)
  "patch fallback continue branch CONT, or rewind past skipped inline early-exit when fb-stub handled it"
  (declare (type u32 cont))
  (if (= cont 0)
      (setq *rec-pos* *rec-ppc-fb-rewind* *rec-ppc-fb-rewind* 0)
      (rec-patch-rel32 cont))
  nil)

(define-rec-call-helpers
  :ctx rec-ppc-ctx :ip0 +ppc-ip0+ :ip1 +ppc-ip1+
  :save-args-fn rec-ppc-save-args :restore-args-fn rec-ppc-restore-args
  :mask-clear-fn rec-ppc-mask-clear :chain-pos-fn rec-ppc-chain-pos
  :sp-sub-arg (rec-ppc (ppcw stdu :rs +ppc-sp+ :ra +ppc-sp+ :ds +ppc-arg-frame-neg-ds+))
  :sp-add-arg (rec-ppc (ppcw addi :rt +ppc-sp+ :ra +ppc-sp+ :si +ppc-arg-frame-size+))
  :save-arg-k (rec-ppc (ppcw std :rs r :ra +ppc-sp+ :ds (ash (+ +ppc-arg-save-base+ (* 8 k)) -2)))
  :load-arg-k (rec-ppc (ppcw ld :rt (+ +ppc-a1+ k) :ra +ppc-sp+ :ds (ash (+ +ppc-arg-save-base+ (* 8 k)) -2)))
  :mask-clear-branch (progn (rec-ppc (ppcw and :rs +ppc-ip1+ :ra +ppc-ip1+ :rb +ppc-ip0+ :rc 1))
                            (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
                            *rec-pos*)
  :load-chain-r (rec-ppc (ppcw ld :rt r :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
  :load-chain-u32 (rec-ppc (ppcw lwz :rt r :ra r :d 0))
  :add-chain-imm (rec-ppc (ppcw addi :rt r :ra r :si i))
  :chain-add-native (when (/= delta 0)
                      (rec-ppc (ppcw ld :rt +ppc-t2+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
                      (rec-ppc-record-add +ppc-t2+ 16 delta 0)))

(defun rec-ppc-fallback-call (i insn step)
  "call C fallback STEP(ctx, insn[, pos]): uses compact shared fb-stub (or fb-pos-stub) when chained and stub is live"
  (declare (type u32 i) (type u64 insn step))
  (rec-mov-imm +ppc-a1+ (if (= *rec-insn-bytes* 8) insn (ldb (byte 32 0) insn)))
  (if (and (= *rec-chain* 1) (= *rec-aot* 0) (/= *rec-ppc-fb-stub* 0)
           (< *rec-native-before* 128) (< (+ i 1) 256))
      (progn
        (setq *rec-br-kept* 0)
        (rec-mov-imm +ppc-t2+ (logior (ash *rec-native-before* 8) (+ i 1)))
        (rec-mov-imm +ppc-ip1+ step)
        (rec-mov-imm +ppc-ip0+ (if (= *rec-step-pos* 1) *rec-ppc-fb-pos-stub* *rec-ppc-fb-stub*))
        (rec-ppc (ppcw mtspr :rs +ppc-ip0+ :spr +ppc-spr-ctr+))
        (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 1))
        (setq *rec-ppc-fb-rewind* *rec-pos*))
      (progn
        (when (= *rec-step-pos* 1)
          (if (= *rec-chain* 1) (rec-ppc-chain-pos +ppc-a2+ i) (rec-mov-imm +ppc-a2+ i)))
        (setq *rec-ppc-fb-rewind* 0)
        (rec-mov +ppc-a0+ (rec-reg :context))
        (rec-emit-entry-call step 0)))
  nil)

(define-rec-scalar-calls +ppc-a0+ +ppc-a1+ +ppc-a2+ +ppc-ret0+ rec-ppc-save-args rec-ppc-restore-args rec-ppc-step-continues rec-ppc-mask-clear
  :fallback-call rec-ppc-fallback-call :fallback-patch rec-ppc-fb-patch
  :fallback-chain t :call-chain t :chain-pos rec-ppc-chain-pos)

(defun rec-emit-zero-wait-note (addr pos scratch)
  "record a zero-wait load at block index POS in the u32[2] at ADDR: z[0] += 1, z[1] = chain->total + POS + 1
   (clobbers SCRATCH, +ppc-ip0+, +ppc-ip1+)"
  (declare (type u64 addr) (type u32 pos) (type u8 scratch))
  (rec-mov-imm scratch addr)
  (rec-ppc (ppcw ld :rt +ppc-ip1+ :ra +ppc-sp+ :ds (ash +ppc-chain-slot+ -2)))
  (rec-ppc (ppcw lwz :rt +ppc-ip0+ :ra scratch :d 0))
  (rec-ppc (ppcw lwz :rt +ppc-ip1+ :ra +ppc-ip1+ :d 0))
  (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si 1))
  (rec-ppc (ppcw addi :rt +ppc-ip1+ :ra +ppc-ip1+ :si (+ pos 1)))
  (rec-ppc (ppcw stw :rs +ppc-ip0+ :ra scratch :d 0))
  (rec-ppc (ppcw stw :rs +ppc-ip1+ :ra scratch :d 4))
  nil)

;;; ---- ahead-of-time host hooks (aot.lisp) ------------------------------------------------------------

;; rec-aot-patch-branch is derived above by DEFINE-REC-RELOC-PATCHER from DEFABI-RELOCS + DEFINSN.

(defun rec-aot-emit-jump (pc kind)
  "emit an unconditional B (+/-32 MiB) jump to PC noted as KIND"
  (declare (type u64 pc) (type u8 kind))
  (rec-ppc-b 0 0)
  (rec-aot-note pc kind)
  nil)

(defun rec-aot-cmp-npc-jne (pc)
  "compare stored next pc (+ppc-ip1+) with PC; branch if not equal -> patch pos"
  (declare (type u64 pc))
  (rec-mov-imm +ppc-ip0+ pc)
  (rec-ppc (ppcw cmp :bf 0 :l 1 :ra +ppc-ip1+ :rb +ppc-ip0+))
  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
  *rec-pos*)

(defun rec-aot-emit-branch-z (reg nz target kind)
  "branch directly to TARGET (noted as KIND) when REG /= 0 (NZ = 1) or REG = 0 (NZ = 0), using
   branch-around-B (+/-32 MiB reach)"
  (declare (type u8 reg nz kind) (type u64 target))
  (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra reg :si 0))
  (rec-ppc-bc (if (= nz 1) +ppc-bo-true+ +ppc-bo-false+) +ppc-bi-eq+ 8)
  (rec-ppc-b 0 0)
  (rec-aot-note target kind)
  nil)

(defun rec-aot-emit-branch-z-skip (reg nz)
  "emit a skip branch when REG /= 0 (NZ = 1) or REG = 0 (NZ = 0) -> patch pos"
  (declare (type u8 reg nz))
  (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra reg :si 0))
  (rec-ppc-bc (if (= nz 1) +ppc-bo-false+ +ppc-bo-true+) +ppc-bi-eq+ 0)
  *rec-pos*)

(defun rec-ppc-aot-addr (r sym)
  "materialize the PC-relative address of AOT symbol SYM into register R via bcl; mflr; addis; addi (clobbers LR)"
  (declare (type u8 r) (type u32 sym))
  (rec-ppc (ppcw bc :bo 20 :bi 31 :bd 1 :aa 0 :lk 1))
  (rec-ppc (ppcw mfspr :rt r :spr +ppc-spr-lr+))
  (rec-ppc (ppcw addis :rt r :ra r :si 0))
  (rec-aot-note sym 4)
  (rec-ppc (ppcw addi :rt r :ra r :si 0))
  nil)

(defun rec-aot-emit-indirect-link (base ncode table-sym text-sym ctx-arg mem-arg)
  "emit inline dense-table tail-jump on the stored next pc (+ppc-ip1+)"
  (declare (type u64 base ncode) (type u32 table-sym text-sym) (type u8 ctx-arg mem-arg))
  (emit-rec-aot-indirect-link ctx-arg mem-arg
    :range-check (progn
                   (rec-mov-imm +ppc-ip0+ base)
                   (rec-ppc (ppcw subf :rt +ppc-ip0+ :ra +ppc-ip0+ :rb +ppc-ip1+))
                   (rec-mov-imm 5 (* 8 ncode))
                   (rec-ppc (ppcw cmpl :bf 0 :l 1 :ra +ppc-ip0+ :rb 5))
                   (rec-ppc-bc +ppc-bo-false+ +ppc-bi-lt+ 0)
                   *rec-pos*)
    :align-check (progn
                   (rec-ppc (ppcw andi. :rs +ppc-ip0+ :ra 5 :ui 7))
                   (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                   *rec-pos*)
    :load-entry-zero (progn
                       (rec-ppc-srdi +ppc-ip0+ +ppc-ip0+ 3)
                       (rec-ppc-sldi +ppc-ip0+ +ppc-ip0+ 2)
                       (rec-ppc-aot-addr 5 table-sym)
                       (rec-ppc (ppcw lwzx :rt 5 :ra 5 :rb +ppc-ip0+))
                       (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra 5 :si 0))
                       (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
                       *rec-pos*)
    :compute-target (progn
                      (rec-ppc-aot-addr +ppc-ip0+ text-sym)
                      (rec-ppc (ppcw add :rt +ppc-ip0+ :ra +ppc-ip0+ :rb 5))
                      (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si (ldb (byte 16 0) -1))))
    :jump-target (progn
                   (rec-ppc (ppcw mtspr :rs +ppc-ip0+ :spr +ppc-spr-ctr+))
                   (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 0))))
  nil)

(defun rec-aot-jump-len () 4)

(define-rec-fixed-frame-aot +ppc-ip1+)

(defun rec-aot-emit-indirect-stubs (base ncode table-sym text-sym save-k)
  "emit the single shared cold AOT stubs (ind_jump, indmiss, epilogue) into *rec-code*"
  (declare (type u64 base ncode) (type u32 table-sym text-sym save-k))
  (rec-prologue-begin)
  (setq *rec-aot-stub-slowret* *rec-pos* *rec-aot-stub-indjump* *rec-pos*)
  (rec-mov-imm +ppc-ip0+ base)
  (rec-ppc (ppcw subf :rt +ppc-ip0+ :ra +ppc-ip0+ :rb +ppc-ip1+))
  (rec-mov-imm 5 (* 8 ncode))
  (rec-ppc (ppcw cmpl :bf 0 :l 1 :ra +ppc-ip0+ :rb 5))
  (rec-ppc-bc +ppc-bo-false+ +ppc-bi-lt+ 0)
  (let ((past *rec-pos*) (odd 0) (none 0))
    (declare (type u32 past odd none))
    (rec-ppc (ppcw andi. :rs +ppc-ip0+ :ra 5 :ui 7))
    (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
    (setq odd *rec-pos*)
    (rec-ppc-srdi +ppc-ip0+ +ppc-ip0+ 3)
    (rec-ppc-sldi +ppc-ip0+ +ppc-ip0+ 2)
    (rec-ppc-aot-addr 5 table-sym)
    (rec-ppc (ppcw lwzx :rt 5 :ra 5 :rb +ppc-ip0+))
    (rec-ppc (ppcw cmpi :bf 0 :l 1 :ra 5 :si 0))
    (rec-ppc-bc +ppc-bo-true+ +ppc-bi-eq+ 0)
    (setq none *rec-pos*)
    (rec-ppc-aot-addr +ppc-ip0+ text-sym)
    (rec-ppc (ppcw add :rt +ppc-ip0+ :ra +ppc-ip0+ :rb 5))
    (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si (ldb (byte 16 0) (- (the (signed-byte 32) save-k) 1))))
    (rec-ppc (ppcw mtspr :rs +ppc-ip0+ :spr +ppc-spr-ctr+))
    (rec-ppc (ppcw bcctr :bo 20 :bi 0 :bh 0 :lk 0))
    (rec-patch-rel32 past)
    (rec-patch-rel32 odd)
    (rec-patch-rel32 none))
  (setq *rec-aot-stub-indmiss* *rec-pos*)
  (rec-ppc-ctx 8 0 +ppc-ip1+ (rec-pc-off))
  (rec-ppc-ctx 8 0 +ppc-ip1+ (rec-npc-off))
  (rec-mov-imm +ppc-a0+ 1)
  (setq *rec-aot-stub-epilogue* *rec-pos*)
  (rec-emit-epilogue)
  nil)

(defmacro ppc-atomic-ll-word (width rt rb)
  "emit the LL instruction for WIDTH derived from core:atomic-strategy on the host PPU ISA"
  (let* ((st (atomic-strategy (isa.ppc:ppu-host-isa) :op :cas :width width :order :seq-cst))
         (ll (getf st :ll)))
    (unless ll (error "emitppc: no atomic LL strategy for width ~D" width))
    `(rec-ppc (ppcw ,(insn-name ll) :rt ,rt :ra 0 :rb ,rb))))

(defmacro ppc-atomic-sc-word (width rs rb)
  "emit the SC instruction for WIDTH derived from core:atomic-strategy on the host PPU ISA"
  (let* ((st (atomic-strategy (isa.ppc:ppu-host-isa) :op :cas :width width :order :seq-cst))
         (sc (getf st :sc)))
    (unless sc (error "emitppc: no atomic SC strategy for width ~D" width))
    `(rec-ppc (ppcw ,(insn-name sc) :rs ,rs :ra 0 :rb ,rb))))

(defun rec-ppc-bswap16 (dst src)
  "DST = byte-swapped low 16 bits of SRC, upper bits 0 (DST /= SRC)"
  (declare (type u8 dst src))
  (rec-ppc (ppcw rlwinm :rs src :ra dst :sh 8 :mb 16 :me 23 :rc 0))
  (rec-ppc (ppcw rlwimi :rs src :ra dst :sh 24 :mb 24 :me 31 :rc 0))
  nil)

(defun rec-ppc-bswap32 (dst src)
  "DST = byte-swapped low 32 bits of SRC, upper 32 bits 0 (DST /= SRC)"
  (declare (type u8 dst src))
  (rec-ppc (ppcw rlwinm :rs src :ra dst :sh 8 :mb 0 :me 31 :rc 0))
  (rec-ppc (ppcw rlwimi :rs src :ra dst :sh 24 :mb 0 :me 7 :rc 0))
  (rec-ppc (ppcw rlwimi :rs src :ra dst :sh 24 :mb 16 :me 23 :rc 0))
  nil)

(defun rec-ppc-bswap64 (dst src t1 t2)
  "DST = byte-swapped 64-bit SRC using temporaries T1, T2 (all distinct)"
  (declare (type u8 dst src t1 t2))
  (rec-ppc-bswap32 t1 src)
  (rec-ppc-srdi t2 src 32)
  (rec-ppc-bswap32 dst t2)
  (rec-ppc (ppcw rldimi :rs t1 :ra dst :sh 0 :sh5 1 :mb 0 :rc 0))
  nil)

(defun rec-ppc-aot-atomic-subword (op wc rd val)
  "8-bit (WC 0) or 16-bit LE (WC 1) atomic RMW/CAS in big-endian memory via 32-bit container LL/SC
   derived from core:atomic-strategy; byte address in +ppc-ip0+ (r11), LE rb value in VAL (a scratch temp)"
  (declare (type u8 op wc rd val))
  (let ((mask (if (= wc 0) #xFF #xFFFF))
        (subm (if (= wc 0) 3 2))
        (waddr (rec-temp))
        (sh (rec-temp))
        (smask (rec-temp))
        (exp (if (= op #x24) (rec-temp) +no-reg+)))
    (declare (type u8 subm waddr sh smask exp) (type u32 mask))
    ;; waddr = aligned word addr (r11 & ~3), sh = BE bit shift (((r11 & subm) ^ subm) << 3)
    (rec-ppc (ppcw rldicr :rs +ppc-ip0+ :ra waddr :sh 0 :sh5 0 :me (ppc-md6 61)))
    (rec-ppc (ppcw andi. :rs +ppc-ip0+ :ra sh :ui subm))
    (rec-ppc (ppcw xori  :rs sh :ra sh :ui subm))
    (rec-ppc-sldi sh sh 3)
    (rec-mov-imm smask mask)
    (if (= wc 1)
        (unless (= op #x25)
          (rec-ppc-bswap16 +ppc-r0+ val)
          (rec-ppc (ppcw slw :rs +ppc-r0+ :ra val :rb sh)))
        (progn
          (rec-ppc (ppcw and :rs val :ra val :rb smask))
          (rec-ppc (ppcw slw :rs val :ra val :rb sh))))
    (when (= op #x24)
      (if (= wc 1)
          (rec-ppc-bswap16 exp +ppc-a0+)
          (rec-ppc (ppcw and :rs +ppc-a0+ :ra exp :rb smask)))
      (rec-ppc (ppcw slw :rs exp :ra exp :rb sh)))
    (rec-ppc (ppcw slw :rs smask :ra smask :rb sh))
    (rec-ppc (ppcw sync))
    (let ((again *rec-pos*) (differ 0))
      (declare (type u32 again differ))
      (ppc-atomic-ll-word 8 +ppc-ip1+ waddr)
      ;; +ppc-a0+ (r3) = old lane bits (shifted, BE order)
      (rec-ppc (ppcw and :rs +ppc-ip1+ :ra +ppc-a0+ :rb smask))
      (when (= op #x24)
        (rec-ppc (ppcw cmp :bf 0 :l 0 :ra +ppc-a0+ :rb exp))
        (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
        (setq differ *rec-pos*))
      ;; +ppc-ip0+ (r11) = new 32-bit word
      (cond ((or (= op #x24) (= op #x29))
             (rec-ppc (ppcw xor :rs +ppc-ip1+ :ra +ppc-ip0+ :rb +ppc-a0+))
             (rec-ppc (ppcw or  :rs +ppc-ip0+ :ra +ppc-ip0+ :rb val)))
            ((= op #x25)
             (if (= wc 1)
                 (progn
                   (rec-ppc (ppcw srw :rs +ppc-a0+ :ra +ppc-ip0+ :rb sh))
                   (rec-ppc-bswap16 +ppc-r0+ +ppc-ip0+)
                   (rec-ppc (ppcw add :rt +ppc-ip0+ :ra +ppc-r0+ :rb val))
                   (rec-ppc-bswap16 +ppc-r0+ +ppc-ip0+)
                   (rec-ppc (ppcw slw :rs +ppc-r0+ :ra +ppc-r0+ :rb sh))
                   (rec-ppc (ppcw xor :rs +ppc-ip1+ :ra +ppc-ip0+ :rb +ppc-a0+))
                   (rec-ppc (ppcw or  :rs +ppc-ip0+ :ra +ppc-ip0+ :rb +ppc-r0+)))
                 (progn
                   (rec-ppc (ppcw add :rt +ppc-r0+ :ra +ppc-a0+ :rb val))
                   (rec-ppc (ppcw and :rs +ppc-r0+ :ra +ppc-r0+ :rb smask))
                   (rec-ppc (ppcw xor :rs +ppc-ip1+ :ra +ppc-ip0+ :rb +ppc-a0+))
                   (rec-ppc (ppcw or  :rs +ppc-ip0+ :ra +ppc-ip0+ :rb +ppc-r0+)))))
            ((= op #x26)
             (rec-ppc (ppcw and :rs +ppc-a0+ :ra +ppc-r0+ :rb val))
             (rec-ppc (ppcw xor :rs +ppc-ip1+ :ra +ppc-ip0+ :rb +ppc-a0+))
             (rec-ppc (ppcw or  :rs +ppc-ip0+ :ra +ppc-ip0+ :rb +ppc-r0+)))
            ((= op #x27)
             (rec-ppc (ppcw or  :rs +ppc-ip1+ :ra +ppc-ip0+ :rb val)))
            (t
             (rec-ppc (ppcw xor :rs +ppc-ip1+ :ra +ppc-ip0+ :rb val))))
      (ppc-atomic-sc-word 8 +ppc-ip0+ waddr)
      (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ (wrap 64 (- again *rec-pos*)))
      (when (= op #x24) (rec-patch-rel32 differ)))
    (rec-ppc (ppcw isync))
    (rec-ppc (ppcw srw :rs +ppc-a0+ :ra +ppc-ip1+ :rb sh))
    (if (= wc 1)
        (progn (rec-ppc-bswap16 +ppc-a0+ +ppc-ip1+) (rec-store-gpr rd +ppc-a0+))
        (progn (ppc-narrow +ppc-ip1+ +ppc-ip1+ 8) (rec-store-gpr rd +ppc-ip1+)))
    (when (/= exp +no-reg+) (rec-temp-free exp +no-reg+))
    (rec-temp-free smask +no-reg+)
    (rec-temp-free sh +no-reg+)
    (rec-temp-free waddr +no-reg+))
  nil)

(defun rec-aot-atomic-p (op wc)
  "on big-endian PPC64: all fences and 1/2/4/8-byte LE atomics are native via byte-swapped LL/SC"
  (declare (type u8 op wc) (ignore op wc))
  t)

(defun rec-aot-emit-atomic (op wc rd ra rb)
  "emit PPC64 sequentially-consistent LE atomic derived from core:atomic-strategy with state flushed"
  (declare (type u8 op wc rd ra rb))
  (if (= op #x2A)
      (when (/= wc 3) (rec-ppc (ppcw sync)))          ; every kind but the compiler's own
      (let ((val (rec-temp)))
        (declare (type u8 val))
        (rec-load-gpr val rb)
        (when (= op #x24) (rec-load-gpr +ppc-a0+ rd))
        (rec-load-gpr +ppc-ip0+ ra)
        (rec-ppc (ppcw add :rt +ppc-ip0+ :ra (rec-reg :membase) :rb +ppc-ip0+))
        (if (< wc 2)
            (rec-ppc-aot-atomic-subword op wc rd val)
            (let ((newv (rec-temp)) (t1 (rec-temp)) (t2 (rec-temp)))
              (declare (type u8 newv t1 t2))
              (unless (= op #x25)
                (if (= wc 2) (rec-ppc-bswap32 newv val) (rec-ppc-bswap64 newv val t1 t2))
                (rec-mov val newv))
              (when (= op #x24)
                (if (= wc 2) (rec-ppc-bswap32 t1 +ppc-a0+) (rec-ppc-bswap64 t1 +ppc-a0+ newv t2)))
              (rec-ppc (ppcw sync))
              (let ((again *rec-pos*) (differ 0))
                (declare (type u32 again differ))
                (if (= wc 2)
                    (ppc-atomic-ll-word 32 +ppc-ip1+ +ppc-ip0+)
                    (ppc-atomic-ll-word 64 +ppc-ip1+ +ppc-ip0+))
                (cond ((= op #x24)
                       (rec-ppc (ppcw cmp :bf 0 :l (if (= wc 2) 0 1) :ra +ppc-ip1+ :rb t1))
                       (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ 0)
                       (setq differ *rec-pos*)
                       (rec-mov newv val))
                      ((= op #x25)
                       (if (= wc 2)
                           (progn (rec-ppc-bswap32 +ppc-a0+ +ppc-ip1+)
                                  (rec-ppc (ppcw add :rt +ppc-a0+ :ra +ppc-a0+ :rb val))
                                  (rec-ppc-bswap32 newv +ppc-a0+))
                           (progn (rec-ppc-bswap64 +ppc-a0+ +ppc-ip1+ t1 t2)
                                  (rec-ppc (ppcw add :rt +ppc-a0+ :ra +ppc-a0+ :rb val))
                                  (rec-ppc-bswap64 newv +ppc-a0+ t1 t2))))
                      ((= op #x26) (rec-ppc (ppcw and :rs +ppc-ip1+ :ra newv :rb val)))
                      ((= op #x27) (rec-ppc (ppcw or  :rs +ppc-ip1+ :ra newv :rb val)))
                      ((= op #x28) (rec-ppc (ppcw xor :rs +ppc-ip1+ :ra newv :rb val)))
                      (t (rec-mov newv val)))
                (if (= wc 2)
                    (ppc-atomic-sc-word 32 newv +ppc-ip0+)
                    (ppc-atomic-sc-word 64 newv +ppc-ip0+))
                (rec-ppc-bc +ppc-bo-false+ +ppc-bi-eq+ (wrap 64 (- again *rec-pos*)))
                (when (= op #x24) (rec-patch-rel32 differ)))
              (rec-ppc (ppcw isync))
              (if (= wc 2)
                  (rec-ppc-bswap32 +ppc-a0+ +ppc-ip1+)
                  (rec-ppc-bswap64 +ppc-a0+ +ppc-ip1+ newv t2))
              (rec-store-gpr rd +ppc-a0+)
              (rec-temp-free t2 +no-reg+)
              (rec-temp-free t1 +no-reg+)
              (rec-temp-free newv +no-reg+)))
        (rec-temp-free val +no-reg+)))
  nil)

(defun rec-ppc-aot-fp-ctx (load double f g)
  "LFS/LFD or STFS/STFD of F<F> at guest register G's slot (big-endian low half +4 for 32-bit float)"
  (declare (type u8 load double f) (type u16 g))
  (let ((off (+ (rec-gpr-off g) (if (= double 1) 0 4)))
        (c (rec-reg :context)))
    (declare (type u32 off) (type u8 c))
    (if (< off 32768)
        (rec-ppc (if (= load 1)
                     (if (= double 1) (ppcw lfd :frt f :ra c :d off) (ppcw lfs :frt f :ra c :d off))
                     (if (= double 1) (ppcw stfd :frt f :ra c :d off) (ppcw stfs :frt f :ra c :d off))))
        (progn
          (rec-mov-imm +ppc-ip0+ off)
          (rec-ppc (if (= load 1)
                       (if (= double 1) (ppcw lfdx :frt f :ra c :rb +ppc-ip0+) (ppcw lfsx :frt f :ra c :rb +ppc-ip0+))
                       (if (= double 1) (ppcw stfdx :frt f :ra c :rb +ppc-ip0+) (ppcw stfsx :frt f :ra c :rb +ppc-ip0+)))))))
  nil)

(defun rec-aot-hcall-fp-arg (double v g)
  "load float (DOUBLE 0) or double (DOUBLE 1) argument V (f1..f8) from guest register G"
  (declare (type u8 double v) (type u16 g))
  (rec-ppc-aot-fp-ctx 1 double (+ 1 v) g))

(defun rec-aot-hcall-ret-fp (double g)
  "store float (DOUBLE 0) or double (DOUBLE 1) return value (f1) into guest register G"
  (declare (type u8 double) (type u16 g))
  (if (= double 1)
      (rec-ppc-aot-fp-ctx 0 1 1 g)
      (progn (rec-ppc (ppcw stfs :frt 1 :ra +ppc-sp+ :d +ppc-vscratch-slot+))
             (rec-ppc (ppcw lwz :rt +ppc-a0+ :ra +ppc-sp+ :d +ppc-vscratch-slot+))
             (rec-store-gpr g +ppc-a0+)))
  nil)

(defun rec-aot-extend-ret (kind)
  "extend narrow integer return in r3 (+ppc-a0+) to 64 bits: KIND 0=s8 1=u8 2=s16 3=u16 4=s32 5=u32"
  (declare (type u8 kind))
  (case kind
    (0 (rec-ppc (ppcw extsb :rs +ppc-a0+ :ra +ppc-a0+)))
    (1 (rec-ppc-clrldi +ppc-a0+ +ppc-a0+ 56))
    (2 (rec-ppc (ppcw extsh :rs +ppc-a0+ :ra +ppc-a0+)))
    (3 (rec-ppc-clrldi +ppc-a0+ +ppc-a0+ 48))
    (4 (rec-ppc (ppcw extsw :rs +ppc-a0+ :ra +ppc-a0+)))
    (5 (rec-ppc-clrldi +ppc-a0+ +ppc-a0+ 32)))
  nil)

(defmacro define-ppc-aot-thunk ()
  "derive REC-AOT-EMIT-THUNK from DEFABI via core:plan-thunk-frame (PPC64 linkage + param save area)"
  (let* ((abi (abi-of-host :ppc))
         (fl (getf (abi abi :frame) :linkage))
         (fp (getf (abi abi :frame) :param-save))
         (sbase (+ fl fp))
         (lr-off (getf (abi abi :frame) :lr-caller-off))
         (tf (plan-thunk-frame abi :max-int 6 :max-float 8 :save-base sbase))
         (sp (getf tf :sp))
         (fb (getf tf :frame-bytes))
         (a0 (getf tf :call-arg0))
         (a1 (getf tf :call-arg1))
         (ri (getf tf :ret-int))
         (rf (getf tf :ret-float)))
    `(defun rec-aot-emit-thunk ()
       "emit the PPC64 C-to-CBC thunk into *rec-code* derived from core:plan-thunk-frame"
       (setq *rec-pos* 0 *rec-aot-nrel* 0)
       (rec-ppc (ppcw mfspr :rt +ppc-r0+ :spr +ppc-spr-lr+))
       (rec-ppc (ppcw std :rs +ppc-r0+ :ra ,sp :ds ,(ash lr-off -2)))
       (rec-ppc (ppcw stdu :rs ,sp :ra ,sp :ds ,(logand (ash (- fb) -2) #x3FFF)))
       ,@(loop for (r . off) in (getf tf :int-slots)
               collect `(rec-ppc (ppcw std :rs ,r :ra ,sp :ds ,(ash off -2))))
       ,@(loop for (r . off) in (getf tf :float-slots)
               collect `(rec-ppc (ppcw stfd :frt ,r :ra ,sp :d ,off)))
       (rec-ppc-aot-addr ,a0 0)
       (rec-ppc (ppcw addi :rt ,a1 :ra ,sp :si ,sbase))
       (rec-ppc-b 0 1)
       (rec-aot-note 0 0)
       (rec-ppc (ppcw ori :rs 0 :ra 0 :ui 0))
       (rec-ppc (ppcw std :rs ,ri :ra ,sp :ds ,(ash sbase -2)))
       (rec-ppc (ppcw lfd :frt ,rf :ra ,sp :d ,sbase))
       (rec-ppc (ppcw addi :rt ,sp :ra ,sp :si ,fb))
       (rec-ppc (ppcw ld :rt +ppc-r0+ :ra ,sp :ds ,(ash lr-off -2)))
       (rec-ppc (ppcw mtspr :rs +ppc-r0+ :spr +ppc-spr-lr+))
       (rec-ppc (ppcw bclr :bo 20 :bi 0 :bh 0 :lk 0))
       nil)))
(define-ppc-aot-thunk)

;;; ---- 128-bit VMX vector registers (v0..v19) and scalar FPRs (f0..f13) -------------------------------
;;;
;;; VMX registers v0..v19 are volatile under PPC64 ELFv1 and ELFv2 (v20..v31 are callee-saved, untouched):
;;; HOST-VECTOR-SPLIT (:alias :pool) places all 20 volatile registers in the shared scratch/alias pool so
;;; long plans (e.g. RSP VCL needing >12 temporaries) fit natively while normal blocks dynamically get
;;; (20 - *rec-vtemps-max*) block-hot aliases.
;;; Scalar FPRs f0..f13 are volatile (f14..f31 callee-saved, untouched) and managed in a separate temp pool
;;; so VMX and scalar FP never collide on Cell PPU's disjoint VR and FPR register files.
;;;
;;; Memory layout note: ctil's kit_u128 is 16-byte aligned and laid out as { uint64_t hi, lo; } on
;;; big-endian hosts, matching VMX lvx/stvx (hi << 64 | lo) directly with no stack bounce or LHS stall.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-vec-host-extra-forms ()
    "PPC64 literal-pool load and disjoint scalar FPR (f0..f13) helpers expanded inside vec.lisp"
    '((defun rec-ppc-splat16-p (hi lo)
        "true when HI:LO has all eight 16-bit halfwords equal and representable by vspltish (simm5 in [-16, 15])"
        (declare (type u64 hi lo))
        (let* ((h (ldb (byte 16 0) lo))
               (w (logior (ash h 16) h))
               (d (logior (ash w 32) w)))
          (declare (type u64 h w d))
          (and (= hi d) (= lo d) (or (<= h 15) (>= h #xFFF0)))))

      (defun rec-ppc-splat8-p (hi lo)
        "true when HI:LO has all sixteen bytes equal and representable by vspltisb (simm5 in [-16, 15])"
        (declare (type u64 hi lo))
        (let* ((b (ldb (byte 8 0) lo))
               (h (logior (ash b 8) b))
               (w (logior (ash h 16) h))
               (d (logior (ash w 32) w)))
          (declare (type u64 b h w d))
          (and (= hi d) (= lo d) (or (<= b 15) (>= b #xF0)))))

      (defun rec-vconst-cheap-p (hi lo)
        "true when HI:LO materializes in 1 PPC64 instruction without a literal-pool load"
        (declare (type u64 hi lo))
        (or (and (= hi 0) (= lo 0))
            (rec-ppc-splat16-p hi lo)
            (rec-ppc-splat8-p hi lo)))

      (defun rec-vconst-emit (r hi lo)
        "materialize 128-bit constant HI:LO into VMX register R: vxor for 0, vspltish/vspltisb for small
         uniform splats, else position-independent +/-2 GiB literal-pool load (bcl 20,31,.+4; mflr; addis; addi; lvx)"
        (declare (type u8 r) (type u64 hi lo))
        (cond
          ((and (= hi 0) (= lo 0))
           (rec-ppc (ppcw vxor :vd r :va r :vb r)))
          ((rec-ppc-splat16-p hi lo)
           (rec-ppc (ppcw vspltish :vd r :simm (ldb (byte 5 0) lo))))
          ((rec-ppc-splat8-p hi lo)
           (rec-ppc (ppcw vspltisb :vd r :simm (ldb (byte 5 0) lo))))
          (t
           ;; bcl 20, 31, .+4 reads PC into LR without disturbing the Cell PPU link stack;
           ;; addis + addi gives signed 32-bit (+/-2 GiB) reach so long VCH/VCL blocks never overflow
           (rec-ppc (ppcw bc :bo 20 :bi 31 :bd 1 :aa 0 :lk 1))
           (rec-ppc (ppcw mfspr :rt +ppc-ip0+ :spr +ppc-spr-lr+))
           (rec-ppc (ppcw addis :rt +ppc-ip0+ :ra +ppc-ip0+ :si 0))
           (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra +ppc-ip0+ :si 0))
           (rec-ppc (ppcw lvx :vd r :ra 0 :rb +ppc-ip0+))
           (rec-pool-read hi lo 8)))
        nil)

      ;; Disjoint scalar FPR temporary allocator over volatile f0..f13 (#x3FFF)
      (declaim (type u32 *rec-ffree*))
      (define-tls *rec-ffree*)
      (defparameter *rec-ffree* #x3FFF "bitmask of free volatile scalar FPRs f0..f13 for the current instruction")

      (defun rec-fbegin-insn ()
        (setq *rec-ffree* #x3FFF)
        nil)

      (defun rec-ftemp ()
        "allocate a volatile scalar FPR temporary from f0..f13"
        (let ((i 0))
          (declare (type u8 i))
          (loop (when (or (logbitp i *rec-ffree*) (>= i 14)) (return)) (setq i (+ i 1)))
          (when (>= i 14) (rec-scratch-exhausted 1) (setq i 0))
          (setq *rec-ffree* (logand *rec-ffree* (lognot (ash 1 i))))
          i))

      (defun rec-ftemp-free (r keep)
        "release volatile scalar FPR temporary R unless it equals KEEP"
        (declare (type u8 r keep))
        (when (and (/= r keep) (< r 14))
          (setq *rec-ffree* (logior *rec-ffree* (ash 1 r))))
        nil)

      (defun rec-fdest (want rwin o1 o2)
        "choose a volatile scalar FPR destination (reusing WANT or RWIN when safe, else a fresh FPR temp)"
        (declare (type u8 want rwin o1 o2))
        (let ((r (cond ((and (/= want +no-reg+) (< want 14)
                             (or (= rwin +no-reg+) (= rwin want) (and (/= o1 want) (/= o2 want))))
                        want)
                       ((and (/= rwin +no-reg+) (< rwin 14) (/= rwin o1) (/= rwin o2)) rwin)
                       (t (rec-ftemp)))))
          (declare (type u8 r))
          (when (/= rwin +no-reg+) (rec-fmov r rwin))
          r))

      (defun rec-fstate-in (off width)
        "a volatile scalar FPR temporary loaded with the WIDTH-bit (32 or 64) float at [context + OFF]"
        (declare (type u32 off) (type u8 width))
        (let ((r (rec-ftemp)))
          (rec-ppc-fctx width 1 r off)
          r))

      (defun rec-vjoin-in (g off)
        "a VMX temporary holding the 128-bit register whose low 64 bits are guest GPR G and high 64 the state at OFF"
        (declare (type u16 g) (type u32 off))
        (let ((r (rec-vtemp)) (a (aref *rec-alias* g)))
          (declare (type u8 r a))
          ;; Big-endian VMX lvx loads bytes 0..7 as high 64 bits and bytes 8..15 as low 64 bits
          (rec-ppc-ctx 8 1 +ppc-ip0+ off)
          (rec-ppc (ppcw std :rs +ppc-ip0+ :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))
          (if (/= a +no-reg+)
              (rec-ppc (ppcw std :rs a :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))
              (progn
                (rec-ppc-ctx 8 1 +ppc-ip0+ (rec-gpr-off g))
                (rec-ppc (ppcw std :rs +ppc-ip0+ :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))))
          (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si +ppc-vscratch-slot+))
          (rec-ppc (ppcw lvx :vd r :ra +ppc-sp+ :rb +ppc-ip0+))
          r))

      (defun rec-fconst-in (width v)
        "a volatile scalar FPR temporary loaded with the WIDTH-bit (32 or 64) IEEE bit pattern V"
        (declare (type u8 width) (type u64 v))
        (let ((r (rec-ftemp)))
          (rec-mov-imm +ppc-ip0+ (if (= width 32) (ldb (byte 32 0) v) v))
          (rec-g2f width r +ppc-ip0+)
          r)))))

(defun rec-ppc-vctx (load r off)
  "128-bit direct VMX load (LOAD 1: lvx) or store (stvx) of register R at 16-byte-aligned [context + OFF]"
  (declare (type u8 load r) (type u32 off))
  (let ((c (rec-reg :context)))
    (declare (type u8 c))
    (if (= off 0)
        (rec-ppc (if (= load 1) (ppcw lvx :vd r :ra 0 :rb c) (ppcw stvx :vd r :ra 0 :rb c)))
        (progn
          (if (< off 32768)
              (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si off))
              (rec-mov-imm +ppc-ip0+ off))
          (rec-ppc (if (= load 1)
                       (ppcw lvx :vd r :ra c :rb +ppc-ip0+)
                       (ppcw stvx :vd r :ra c :rb +ppc-ip0+))))))
  nil)

(define-rec-vec-host :ppc rec-ppc-vctx (rec-ppc (ppcw vor :vd dst :va src :vb src)))

(defun rec-vctx-load-word0 (r off width)
  "load narrow WIDTH-bit (8/16/32) state slot at [context + OFF] into VMX word 0 (bits 96..127), other words 0"
  (declare (type u8 r width) (type u32 off))
  (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si 0))
  (rec-ppc (ppcw std :rs +ppc-ip0+ :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))
  (rec-ppc (ppcw std :rs +ppc-ip0+ :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))
  (rec-ppc-ctx (rec-slot-bytes width) 1 +ppc-ip0+ off)
  (rec-ppc (ppcw stw :rs +ppc-ip0+ :ra +ppc-sp+ :d +ppc-vscratch-slot+))
  (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si +ppc-vscratch-slot+))
  (rec-ppc (ppcw lvx :vd r :ra +ppc-sp+ :rb +ppc-ip0+))
  nil)

(defun rec-vctx-store-word0 (r off width)
  "store VMX word 0 (bits 96..127) of register R into narrow WIDTH-bit (8/16/32) state slot at [context + OFF]"
  (declare (type u8 r width) (type u32 off))
  (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si +ppc-vscratch-slot+))
  (rec-ppc (ppcw stvx :vd r :ra +ppc-sp+ :rb +ppc-ip0+))
  (rec-ppc (ppcw lwz :rt +ppc-ip0+ :ra +ppc-sp+ :d +ppc-vscratch-slot+))
  (rec-ppc-ctx (rec-slot-bytes width) 0 +ppc-ip0+ off)
  nil)

(defun rec-v2g-word0 (dst src)
  "extract VMX word 0 (bits 96..127, :word tile) from vSRC into GPR DST, zero-extended"
  (declare (type u8 dst src))
  (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si +ppc-vscratch-slot+))
  (rec-ppc (ppcw stvx :vd src :ra +ppc-sp+ :rb +ppc-ip0+))
  (rec-ppc (ppcw lwz :rt dst :ra +ppc-sp+ :d +ppc-vscratch-slot+))
  nil)

(defun rec-vjoin-out (g off r)
  "the 128-bit register whose low 64 bits are guest GPR G and high 64 the state at OFF = VMX register R"
  (declare (type u16 g) (type u32 off) (type u8 r))
  (let ((a (aref *rec-alias* g)))
    (declare (type u8 a))
    (rec-ppc (ppcw addi :rt +ppc-ip0+ :ra 0 :si +ppc-vscratch-slot+))
    (rec-ppc (ppcw stvx :vd r :ra +ppc-sp+ :rb +ppc-ip0+))
    (rec-ppc (ppcw ld :rt +ppc-ip0+ :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))
    (rec-ppc-ctx 8 0 +ppc-ip0+ off)
    (if (/= a +no-reg+)
        (progn
          (rec-ppc (ppcw ld :rt a :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))
          (setq *rec-dirty* (logior *rec-dirty* (ash 1 (rec-alias-slot a)))))
        (progn
          (rec-ppc (ppcw ld :rt +ppc-ip0+ :ra +ppc-sp+ :ds (ash (+ +ppc-vscratch-slot+ 8) -2)))
          (rec-ppc-ctx 8 0 +ppc-ip0+ (rec-gpr-off g)))))
  nil)

(defun rec-fmov (dst src)
  "scalar FPR register copy fDST = fSRC via fmr"
  (declare (type u8 dst src))
  (unless (= dst src)
    (rec-ppc (ppcw fmr :frt dst :frb src)))
  nil)

(defun rec-ppc-fctx (width load r off)
  "32-bit (lfs/stfs) or 64-bit (lfd/stfd) scalar FP load (LOAD 1) or store of FPR R at [context + OFF]"
  (declare (type u8 width load r) (type u32 off))
  (let ((c (rec-reg :context)))
    (declare (type u8 c))
    (if (< off 32768)
        (rec-ppc (if (= load 1)
                     (if (= width 32) (ppcw lfs :frt r :ra c :d off) (ppcw lfd :frt r :ra c :d off))
                     (if (= width 32) (ppcw stfs :frt r :ra c :d off) (ppcw stfd :frt r :ra c :d off))))
        (progn
          (rec-mov-imm +ppc-ip0+ off)
          (rec-ppc (if (= load 1)
                       (if (= width 32) (ppcw lfsx :frt r :ra c :rb +ppc-ip0+) (ppcw lfdx :frt r :ra c :rb +ppc-ip0+))
                       (if (= width 32) (ppcw stfsx :frt r :ra c :rb +ppc-ip0+) (ppcw stfdx :frt r :ra c :rb +ppc-ip0+)))))))
  nil)

(defun rec-g2f (width dst src)
  "GPR -> scalar FPR transfer via frame scratch slot (stw+lfs for 32-bit, std+lfd for 64-bit)"
  (declare (type u8 width dst src))
  (if (= width 32)
      (progn (rec-ppc (ppcw stw :rs src :ra +ppc-sp+ :d +ppc-vscratch-slot+))
             (rec-ppc (ppcw lfs :frt dst :ra +ppc-sp+ :d +ppc-vscratch-slot+)))
      (progn (rec-ppc (ppcw std :rs src :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))
             (rec-ppc (ppcw lfd :frt dst :ra +ppc-sp+ :d +ppc-vscratch-slot+))))
  nil)

(defun rec-f2g (width dst src)
  "scalar FPR -> GPR transfer via frame scratch slot (stfs+lwz for 32-bit, stfd+ld for 64-bit)"
  (declare (type u8 width dst src))
  (if (= width 32)
      (progn (rec-ppc (ppcw stfs :frt src :ra +ppc-sp+ :d +ppc-vscratch-slot+))
             (rec-ppc (ppcw lwz :rt dst :ra +ppc-sp+ :d +ppc-vscratch-slot+)))
      (progn (rec-ppc (ppcw stfd :frt src :ra +ppc-sp+ :d +ppc-vscratch-slot+))
             (rec-ppc (ppcw ld :rt dst :ra +ppc-sp+ :ds (ash +ppc-vscratch-slot+ -2)))))
  nil)

(defun rec-f2g-i32 (dst src)
  "low 32 integer bits of FPR SRC (e.g. fctiwz) -> GPR DST zero-extended via big-endian stfd + lwz (+4)"
  (declare (type u8 dst src))
  (rec-ppc (ppcw stfd :frt src :ra +ppc-sp+ :d +ppc-vscratch-slot+))
  (rec-ppc (ppcw lwz :rt dst :ra +ppc-sp+ :d (+ +ppc-vscratch-slot+ 4)))
  nil)

(defun rec-spill-gpr-load (r off)
  "load 64-bit GPR R from spill slot at [context + OFF]"
  (declare (type u8 r) (type u32 off))
  (rec-ppc-ctx 8 1 r off))

(defun rec-spill-gpr-store (r off)
  "store 64-bit GPR R to spill slot at [context + OFF]"
  (declare (type u8 r) (type u32 off))
  (rec-ppc-ctx 8 0 r off))

(defun rec-pool-patch (at target ib)
  "patch the ADDIS/ADDI pair at AT and AT+4 to point to literal pool entry TARGET relative to AT-4
   via DEFABI-RELOCS :pool-ha / :pool-lo + DEFINSN"
  (declare (type u32 at target ib) (ignore ib))
  (rec-patch-code-reloc :ppc (isa.ppc:ppu-host-isa) :pool-ha at target
                        :on-overflow (rec-ppc-branch-overflow at target 15))
  (rec-patch-code-reloc :ppc (isa.ppc:ppu-host-isa) :pool-lo (+ at 4) target
                        :on-overflow (rec-ppc-branch-overflow at target 15))
  nil)
