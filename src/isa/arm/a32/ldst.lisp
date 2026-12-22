;;;; ldst.lisp - AArch32 loads and stores of one register or two: the Sail's execute functions, and A32's encodings of them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp. The address is Rn plus or minus the offset (ADD); INDEX
;;;; picks the offset address or Rn itself (post-indexed); WBACK writes the
;;;; offset address back to Rn. Single accesses are MemU's: any alignment
;;;; (SCTLR.A = 0, ARMv8-A). LDRD and STRD are MemA's: a word that is not
;;;; aligned raises :alignment. The unprivileged forms (LDRT, STRT ...) are
;;;; the plain ones at EL0, post-indexed. A load of the pc (LoadWritePC)
;;;; from an address not word-aligned is UNPREDICTABLE. A body raises before
;;;; it writes anything (docs/norm.md, topic 3).

(in-package :isa.a32)

;; Rn plus or minus OFFSET, and the address the access uses
(defmacro with-address ((addr oa) (n offset add index) &body body)
  (let ((base (gensym "BASE")))
    `(let* ((,base (r ,n))
            (,oa (wrap 32 (if ,add (+ ,base ,offset) (- ,base ,offset))))
            (,addr (if ,index ,oa ,base)))
       ,@body)))

;; the value a load of SIZE bytes gives: zero- or sign-extended
;; Before ARMv7 (ARMv6 with SCTLR.U 0, and earlier: the models without
;; :armv7) a word load from an address not word-aligned reads the aligned
;; word rotated right by 8 times the address's bits 1-0 ([ARMARM5] A4.1.23,
;; A2.8), and a halfword's ignores bit 0 (UNPREDICTABLE there; the choice
;; here, the ARMv6 legacy behaviour's *(unverified for the ARM7TDMI, which
;; rotates)*). The a9 and a57 read any alignment (SCTLR.A 0)
;; ARMv6 with CP15 (the arm11) reads SCTLR.U: 1, any alignment (cp15.lisp)
;; The ARM7TDMI (:half-rotate) rotates a halfword too: LDRH from an odd address gives the aligned halfword
;; rotated right by 8 in 32 bits, and LDRSH from one the byte there sign-extended, as LDRSB ([SCARLETNX-AGB],
;; as mGBA has it, *(unverified)*; [GBATESTS] arm/halfword_transfer.asm tests 408 and 409 check it on the
;; console)
;; With a machine's bus (the a32-bus switch, bus.lisp) the address goes to the bus whole, as the CPU puts it on
;; its address lines, and the bus drops the bits below the width, as the machines' memories do; one 8 bits
;; wide (the GBA's save memory) answers the byte the whole address names.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun legacy-aligned (addr mask) (if (build-has :a32-bus) addr `(logand ,addr ,mask))))
(defmacro load-value (size addr signed &environment env)
  (if (and (= size 2) (a32-has-in env :half-rotate))
      (if signed
          `(if (= (logand ,addr 1) 1) (wrap 32 (sext 8 (mem 8 ,addr))) (wrap 32 (sext 16 (mem 16 ,addr))))
          `(rotr 32 (mem 16 ,(legacy-aligned addr #xFFFFFFFE)) (* 8 (logand ,addr 1))))
      (let* ((legacy (cond ((= size 4) `(rotr 32 (mem 32 ,(legacy-aligned addr #xFFFFFFFC)) (* 8 (logand ,addr 3))))
                           ((= size 2) `(mem 16 ,(legacy-aligned addr #xFFFFFFFE)))
                           (t `(mem 8 ,addr))))
             (v (cond ((a32-has-in env :armv7) `(mem ,(* 8 size) ,addr))
                      ((and (v6-align-p env) (> size 1)) `(if (= (sctlr-u) 1) (mem ,(* 8 size) ,addr) ,legacy))
                      (t legacy))))
        (if (and signed (< size 4)) `(wrap 32 (sext ,(* 8 size) ,v)) v))))

;; the address a store of SIZE bytes uses: before ARMv7 the bits below the
;; size are ignored ([ARMARM5] A2.8), by the bus where the machine has one
;; (LEGACY-ALIGNED)
(defmacro store-address (size addr &environment env)
  (let ((legacy (legacy-aligned addr (if (= size 4) #xFFFFFFFC #xFFFFFFFE))))
    (cond ((or (a32-has-in env :armv7) (= size 1)) addr)
          ((v6-align-p env) `(if (= (sctlr-u) 1) ,addr ,legacy))
          (t legacy))))

;; (single-aligned (size addr) body...): BODY, or with SCTLR.A 1 (the
;; arm11) :alignment for an address not aligned to SIZE (LDR, STR, LDRH ...)
;; (the forms themselves on the other models: their code stays the same)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun single-aligned-forms (env size addr body)
    (if (and (v6-align-p env) (> size 1))
        `((if (and (= (sctlr-a) 1) (/= (logand ,addr ,(- size 1)) 0)) (raise :alignment) (progn ,@body)))
        body)))
(defmacro single-aligned ((size addr) &body body &environment env)
  (let ((forms (single-aligned-forms env size addr body)))
    (if (cdr forms) `(progn ,@forms) (car forms))))

;; the value a store of R15 gives (STR, STM): PC + 8, or the instruction's
;; address + 12 where the model's :pc-store-offset is 12 (IMPLEMENTATION
;; DEFINED in ARMv4 and ARMv5, [ARMARM5] A2.4.3: the ARM7TDMI's
;; [ARM7TDMITRM] *(unverified)*)
(defmacro pc-store-value (&environment env)
  (if (eql (getf (find-model (a32-env-model env)) :pc-store-offset 8) 12)
      '(wrap 32 (+ (insn-pc) 12))
      '(r 15)))
;; R_read(n) of a register a store writes to memory
(defmacro store-r (n &environment env)
  (if (eql (getf (find-model (a32-env-model env)) :pc-store-offset 8) 12)
      `(if (= ,n 15) (pc-store-value) (r ,n))
      `(r ,n)))

;;; ---- the execute functions ---------------------------------------------------------

;; LDR, LDRB, LDRH, LDRSB, LDRSH (immediate, register; [instrs32]
;; LDR_i_OpA ... LDRSH_r_Op_A) and the unprivileged forms: data, then the
;; write-back, then Rt (LoadWritePC for a word into the pc)
(defmacro load-op (size signed tt n offset add index wback &environment env)
  (let* ((addr (gensym "ADDR")) (oa (gensym "OA")) (data (gensym "DATA"))
         (commit (if (= size 4)
                     `(if (and (= ,tt 15) (/= (logand ,addr 3) 0))
                          (raise :unpredictable)
                          (progn
                            (when ,wback (set-r ,n ,oa))
                            (if (= ,tt 15) (load-write-pc ,data) (set-r ,tt ,data))))
                     `(progn
                        (when ,wback (set-r ,n ,oa))
                        (set-r ,tt ,data))))
         (guarded (if (and (build-has :a32-bus) (a32-has-in env :cp15))
                      `(when (= (arm-exc cpu) 0) ,commit)
                      commit)))
    `(with-address (,addr ,oa) (,n ,offset ,add ,index)
      (single-aligned (,size ,addr)
       (let ((,data (load-value ,size ,addr ,signed)))
         ,guarded)))))

;; the literal forms ([instrs32] LDR_l_Op_A ...): from Align(PC, 4)
;; plus or minus the offset, with no write-back
(defmacro load-literal-op (size signed tt add imm32 &environment env)
  (let* ((addr (gensym "ADDR")) (data (gensym "DATA"))
         (pc `(wrap 32 (if ,add (+ (pc-align4) ,imm32) (- (pc-align4) ,imm32))))
         (raw-write (if (= size 4)
                        `(if (and (= ,tt 15) (/= (logand ,addr 3) 0))
                             (raise :unpredictable)
                             (if (= ,tt 15) (load-write-pc ,data) (set-r ,tt ,data)))
                        `(set-r ,tt ,data)))
         (write (if (and (build-has :a32-bus) (a32-has-in env :cp15))
                    `(when (= (arm-exc cpu) 0) ,raw-write)
                    raw-write)))
    (if (and (v6-align-p env) (> size 1))
        `(let ((,addr ,pc))
           (single-aligned (,size ,addr)
             (let ((,data (load-value ,size ,addr ,signed))) ,write)))
        `(let* ((,addr ,pc) (,data (load-value ,size ,addr ,signed))) ,write))))

;; STR, STRB, STRH ([instrs32] STR_i_OpA ... STRH_r_Op_A) and the
;; unprivileged forms: Rt (the pc's PCStoreValue, R15) at the address,
;; then the write-back
(defmacro store-op (size tt n offset add index wback &environment env)
  (let* ((addr (gensym "ADDR")) (oa (gensym "OA"))
         (wb (if (and (build-has :a32-bus) (a32-has-in env :cp15))
                 `(when (and ,wback (= (arm-exc cpu) 0)) (set-r ,n ,oa))
                 `(when ,wback (set-r ,n ,oa)))))
    `(with-address (,addr ,oa) (,n ,offset ,add ,index)
       ,@(single-aligned-forms env size addr
           `((set-mem ,(* 8 size) (store-address ,size ,addr) ,(if (= size 4) `(store-r ,tt) `(logand (r ,tt) ,(ones (* 8 size)))))
             ,wb)))))

;; LDRD ([instrs32] LDRD_i_Op_A, LDRD_r_Op_A): Rt from the address, Rt2
;; from the next word, then the write-back; MemA: word-aligned. A32's Rt2
;; is Rt + 1, T32's a field
(defmacro loadd-op (tt t2 n offset add index wback)
  (let ((addr (gensym "ADDR")) (oa (gensym "OA")))
    `(with-address (,addr ,oa) (,n ,offset ,add ,index)
       (if (/= (logand ,addr 3) 0)
           (raise :alignment)
           (let ((lo (mem 32 ,addr)) (hi (mem 32 (wrap 32 (+ ,addr 4)))))
             (set-r ,tt lo)
             (set-r ,t2 hi)
             (when ,wback (set-r ,n ,oa)))))))
(defmacro loadd-literal-op (tt t2 add imm32)
  (let ((addr (gensym "ADDR")))
    `(let ((,addr (wrap 32 (if ,add (+ (pc-align4) ,imm32) (- (pc-align4) ,imm32)))))
       (if (/= (logand ,addr 3) 0)
           (raise :alignment)
           (let ((lo (mem 32 ,addr)) (hi (mem 32 (wrap 32 (+ ,addr 4)))))
             (set-r ,tt lo)
             (set-r ,t2 hi))))))

;; STRD ([instrs32] STRD_i_Op_A, STRD_r_Op_A)
(defmacro stored-op (tt t2 n offset add index wback)
  (let ((addr (gensym "ADDR")) (oa (gensym "OA")))
    `(with-address (,addr ,oa) (,n ,offset ,add ,index)
       (if (/= (logand ,addr 3) 0)
           (raise :alignment)
           (progn
             (set-mem 32 ,addr (r ,tt))
             (set-mem 32 (wrap 32 (+ ,addr 4)) (r ,t2))
             (when ,wback (set-r ,n ,oa)))))))

;;; ---- A32's operands --------------------------------------------------------------------
;; P U W: index, add, write-back (P 0 or W 1)
(defmacro p-index () '(= p 1))
(defmacro u-add () '(= u 1))
(defmacro pw-wback () '(or (= p 0) (= w 1)))
(defmacro imm8hl () '(logior (ash imm4h 4) imm4l))
;; Rm shifted by DecodeImmShift (the offset of the register forms)
(defmacro offset-shifted () '(shift-value (r rm) (imm-shift-type stype imm5) (imm-shift-amount stype imm5) (reg-field cpsr c)))

(defmacro unpredictable-if (test &body body) `(if ,test (raise :unpredictable) (progn ,@body)))

;; a write-back to the register a single load or store transfers: UNPREDICTABLE ([ARMARM5] A5.2, [ARMARM7]),
;; but on the ARM7TDMI (:wback-rt) its order: the write-back, then a load's data into Rt (the data wins); a
;; store stores Rt as it was before the write-back (LOAD-OP, STORE-OP; [SCARLETNX-AGB] cpu.c's transfer
;; quirk, *(unverified)*; [GBATESTS] arm/single_transfer.asm checks it on the console)
(defmacro wback-rt (n tt &environment env) (if (a32-has-in env :wback-rt) nil `(= ,n ,tt)))

;;; ---- A32: LDR, LDRB, STR, STRB (immediate, literal, register) --------------------------
;; P 0 with W 1 is the unprivileged form's (LDRT ...), taken first; Rn 1111
;; is the literal form's, taken first, where P 0 W 1 would be LDRT with Rn
;; 15: UNPREDICTABLE, as any write-back of a literal form
(defa32 ldr-i-a1 (unpredictable-if (and (pw-wback) (wback-rt rn rt))
                   (load-op 4 nil rt rn imm12 (u-add) (p-index) (pw-wback))))
(defa32 ldr-l-a1 (unpredictable-if (pw-wback) (load-literal-op 4 nil rt (u-add) imm12)))
(defa32 ldr-r-a1 (unpredictable-if (or (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                   (load-op 4 nil rt rn (offset-shifted) (u-add) (p-index) (pw-wback))))
(defa32 ldrb-i-a1 (unpredictable-if (or (= rt 15) (and (pw-wback) (wback-rt rn rt)))
                    (load-op 1 nil rt rn imm12 (u-add) (p-index) (pw-wback))))
(defa32 ldrb-l-a1 (unpredictable-if (or (= rt 15) (pw-wback)) (load-literal-op 1 nil rt (u-add) imm12)))
(defa32 ldrb-r-a1 (unpredictable-if (or (= rt 15) (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                    (load-op 1 nil rt rn (offset-shifted) (u-add) (p-index) (pw-wback))))
(defa32 str-i-a1 (unpredictable-if (and (pw-wback) (or (= rn 15) (wback-rt rn rt)))
                   (store-op 4 rt rn imm12 (u-add) (p-index) (pw-wback))))
(defa32 str-r-a1 (unpredictable-if (or (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                   (store-op 4 rt rn (offset-shifted) (u-add) (p-index) (pw-wback))))
(defa32 strb-i-a1 (unpredictable-if (or (= rt 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                    (store-op 1 rt rn imm12 (u-add) (p-index) (pw-wback))))
(defa32 strb-r-a1 (unpredictable-if (or (= rt 15) (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                    (store-op 1 rt rn (offset-shifted) (u-add) (p-index) (pw-wback))))

;;; ---- A32: LDRH, LDRSB, LDRSH, STRH (immediate, literal, register) -----------------------
;; the register forms' offset is Rm, unshifted
(defa32 ldrh-i-a1 (unpredictable-if (or (= rt 15) (and (pw-wback) (wback-rt rn rt)))
                    (load-op 2 nil rt rn (imm8hl) (u-add) (p-index) (pw-wback))))
(defa32 ldrh-l-a1 (unpredictable-if (or (= rt 15) (pw-wback)) (load-literal-op 2 nil rt (u-add) (imm8hl))))
(defa32 ldrh-r-a1 (unpredictable-if (or (= rt 15) (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                    (load-op 2 nil rt rn (r rm) (u-add) (p-index) (pw-wback))))
(defa32 ldrsb-i-a1 (unpredictable-if (or (= rt 15) (and (pw-wback) (wback-rt rn rt)))
                     (load-op 1 t rt rn (imm8hl) (u-add) (p-index) (pw-wback))))
(defa32 ldrsb-l-a1 (unpredictable-if (or (= rt 15) (pw-wback)) (load-literal-op 1 t rt (u-add) (imm8hl))))
(defa32 ldrsb-r-a1 (unpredictable-if (or (= rt 15) (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                     (load-op 1 t rt rn (r rm) (u-add) (p-index) (pw-wback))))
(defa32 ldrsh-i-a1 (unpredictable-if (or (= rt 15) (and (pw-wback) (wback-rt rn rt)))
                     (load-op 2 t rt rn (imm8hl) (u-add) (p-index) (pw-wback))))
(defa32 ldrsh-l-a1 (unpredictable-if (or (= rt 15) (pw-wback)) (load-literal-op 2 t rt (u-add) (imm8hl))))
(defa32 ldrsh-r-a1 (unpredictable-if (or (= rt 15) (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                     (load-op 2 t rt rn (r rm) (u-add) (p-index) (pw-wback))))
(defa32 strh-i-a1 (unpredictable-if (or (= rt 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                    (store-op 2 rt rn (imm8hl) (u-add) (p-index) (pw-wback))))
(defa32 strh-r-a1 (unpredictable-if (or (= rt 15) (= rm 15) (and (pw-wback) (or (= rn 15) (wback-rt rn rt))))
                    (store-op 2 rt rn (r rm) (u-add) (p-index) (pw-wback))))

;;; ---- A32: LDRD, STRD (immediate, literal, register) -------------------------------------
;; Rt odd, Rt2 (Rt + 1) the pc, P 0 with W 1, and a write-back to Rt or Rt2 are UNPREDICTABLE
(defa32 ldrd-i-a1 (unpredictable-if (or (= (logand rt 1) 1) (and (= p 0) (= w 1)) (= rt 14)
                                        (and (pw-wback) (or (= rn rt) (= rn (+ rt 1)))))
                    (loadd-op rt (+ rt 1) rn (imm8hl) (u-add) (p-index) (pw-wback))))
(defa32 ldrd-l-a1 (unpredictable-if (or (= (logand rt 1) 1) (= rt 14)) (loadd-literal-op rt (+ rt 1) (u-add) (imm8hl))))
(defa32 ldrd-r-a1 (unpredictable-if (or (= (logand rt 1) 1) (and (= p 0) (= w 1)) (= rt 14) (= rm 15) (= rm rt)
                                        (= rm (+ rt 1)) (and (pw-wback) (or (= rn 15) (= rn rt) (= rn (+ rt 1)))))
                    (loadd-op rt (+ rt 1) rn (r rm) (u-add) (p-index) (pw-wback))))
(defa32 strd-i-a1 (unpredictable-if (or (= (logand rt 1) 1) (and (= p 0) (= w 1)) (= rt 14)
                                        (and (pw-wback) (or (= rn 15) (= rn rt) (= rn (+ rt 1)))))
                    (stored-op rt (+ rt 1) rn (imm8hl) (u-add) (p-index) (pw-wback))))
(defa32 strd-r-a1 (unpredictable-if (or (= (logand rt 1) 1) (and (= p 0) (= w 1)) (= rt 14) (= rm 15)
                                        (and (pw-wback) (or (= rn 15) (= rn rt) (= rn (+ rt 1)))))
                    (stored-op rt (+ rt 1) rn (r rm) (u-add) (p-index) (pw-wback))))

;;; ---- A32: the unprivileged forms (LDRT ... STRHT), post-indexed ------------------------
;; Rn 15 and Rn = Rt are UNPREDICTABLE, and Rt 15 but for STRT's; A2's Rm 15 too
(defmacro unpriv (form &key (rt15 t) reg)
  `(unpredictable-if (or ,@(when rt15 '((= rt 15))) (= rn 15) (= rn rt) ,@(when reg '((= rm 15)))) ,form))
(defa32 ldrt-a1 (unpriv (load-op 4 nil rt rn imm12 (u-add) nil t)))
(defa32 ldrt-a2 (unpriv (load-op 4 nil rt rn (offset-shifted) (u-add) nil t) :reg t))
(defa32 ldrbt-a1 (unpriv (load-op 1 nil rt rn imm12 (u-add) nil t)))
(defa32 ldrbt-a2 (unpriv (load-op 1 nil rt rn (offset-shifted) (u-add) nil t) :reg t))
(defa32 ldrht-a1 (unpriv (load-op 2 nil rt rn (imm8hl) (u-add) nil t)))
(defa32 ldrht-a2 (unpriv (load-op 2 nil rt rn (r rm) (u-add) nil t) :reg t))
(defa32 ldrsbt-a1 (unpriv (load-op 1 t rt rn (imm8hl) (u-add) nil t)))
(defa32 ldrsbt-a2 (unpriv (load-op 1 t rt rn (r rm) (u-add) nil t) :reg t))
(defa32 ldrsht-a1 (unpriv (load-op 2 t rt rn (imm8hl) (u-add) nil t)))
(defa32 ldrsht-a2 (unpriv (load-op 2 t rt rn (r rm) (u-add) nil t) :reg t))
(defa32 strt-a1 (unpriv (store-op 4 rt rn imm12 (u-add) nil t) :rt15 nil))
(defa32 strt-a2 (unpriv (store-op 4 rt rn (offset-shifted) (u-add) nil t) :rt15 nil :reg t))
(defa32 strbt-a1 (unpriv (store-op 1 rt rn imm12 (u-add) nil t)))
(defa32 strbt-a2 (unpriv (store-op 1 rt rn (offset-shifted) (u-add) nil t) :reg t))
(defa32 strht-a1 (unpriv (store-op 2 rt rn (imm8hl) (u-add) nil t)))
(defa32 strht-a2 (unpriv (store-op 2 rt rn (r rm) (u-add) nil t) :reg t))
;; (word-aligned (addr) body...): BODY, or on the arm11 with SCTLR.U or A
;; 1, :alignment for an address not word-aligned (SWP; cp15.lisp)
(defmacro word-aligned ((addr) &body body &environment env)
  (if (v6-align-p env)
      `(if (and (/= (logand ,addr 3) 0) (= (logior (sctlr-u) (sctlr-a)) 1)) (raise :alignment) (progn ,@body))
      `(progn ,@body)))

;;; ---- SWP, SWPB (ARMv4 to ARMv6: :swp; [ARMARM5] A4.1.108-109) ---------------------------
;; Rt := the word (rotated as LDR's) or byte at Rn, then Rt2 stored there.
;; Rn, Rt or Rt2 15, and Rn = Rt or Rt2, are UNPREDICTABLE. One guest
;; thread runs at a time on the interpreter: the two accesses are atomic.
;; Not in the Sail (ARMv8 removed it)
(defa32enc swp-a1 "cond:4 00010 b:1 00 rn:4 rt:4 00001001 rt2:4" :set a32 :sail nil)
(defa32 swp-a1 (:feature :swp)
  (unpredictable-if (or (= rn 15) (= rt 15) (= rt2 15) (= rn rt) (= rn rt2))
    (let ((addr (r rn)) (v (r rt2)))
      (if (= b 1)
          (let ((old (mem 8 addr))) (set-mem 8 addr (logand v #xFF)) (set-r rt old))
          (word-aligned (addr)
            (let ((old (load-value 4 addr nil))) (set-mem 32 (store-address 4 addr) v) (set-r rt old)))))))
