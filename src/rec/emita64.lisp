;;;; emita64.lisp - writing a block's A64 code: the host layer of the recompiler on AArch64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The A64 host supplies the forms for the scalar protocol in emit.lisp. Each word is an
;;;; encoding of src/isa/a64 with its fields filled (A64W: the encoding's fixed bits and each field put at its
;;;; place, worked out when the emitter is compiled), so no form is written twice.
;;;;
;;;; A block is a function uint32_t block(state *cpu, uint8_t *mem), AAPCS64:
;;;;
;;;;   exit:   ldp x27, x28, [sp, #80] ... ldp x29, x30, [sp], #112; ret    <- early exits branch here
;;;;   entry:  stp x29, x30, [sp, #-112]!; stp x19, x20 ... x27, x28        (the callee-saved registers, all
;;;;           mov context, x0; mov membase, x1                             of them: one frame for every block)
;;;;           ldr alias, [context, gpr]  (each hot guest GPR)
;;;;           ... one guest instruction after the other ...
;;;;           str alias, [context, gpr]  (each one written)
;;;;           pc = npc = the next guest address; w0 = instructions run; b exit
;;;;
;;;; The map (src/rec/<guest>a64m.lisp) keeps context and membase in callee-saved registers, so a call into the
;;;; interpreter (a fallback) or the runtime keeps them with no save around it. X16 and X17 (IP0, IP1) are the
;;;; emitter's own: a constant's or a far offset's register, never a temporary; X18 is the platform's (Android's
;;;; shadow call stack) and never written. A branch inside the block is a B or B.cond whose immediate is patched
;;;; once its target is known (REC-PATCH-REL32: the place after the branch word, as x86's rel32 end).
;;;;
;;;; Guest memory is [membase + the 32-bit address]: the runtime's flat reservation (tools/ctil/resolute/unix,
;;;; CTIL_MEM_PTR). Off x86 the runtime keeps a guest's aliases of its own memory in software (CTIL_SOFT_ALIAS:
;;;; host-fmem-alias, the 3DS's and the Xbox's), which such a load would not see; the PS3 makes none.

(in-package :rec)

;;; ---- the encoder ------------------------------------------------------------------------------------

(define-rec-word-encoder isa.a64::a64 a64-enc-insn a64w rec-a64
  :nop-word (a64w hint :crm 0 :op2 0) :pool-pad t)

;; calling-convention registers and frame geometry derived from DEFABI (aapcs64)
(define-rec-abi-layout :a64 a64-abi a64-frame a64-call-frame a64-abi-val rec-a64-chain-entry-off
  :extra-slots 1 :call-args 5 :chain-fixed-words 2 :save-pair-p t)

(defconstant +a64-zr+             (a64-abi-val :reg :sp) "SP / XZR (DEFABI :sp)")
(defconstant +a64-fp+             (a64-abi-val :reg :fp) "frame pointer (DEFABI :fp)")
(defconstant +a64-lr+             (a64-abi-val :reg :link) "link register (DEFABI :link)")
(defconstant +a64-a0+             (a64-abi-val :arg 0) "arg0 (DEFABI :args)")
(defconstant +a64-a1+             (a64-abi-val :arg 1) "arg1 (DEFABI :args)")
(defconstant +a64-a2+             (a64-abi-val :arg 2) "arg2 (DEFABI :args)")
(defconstant +a64-ret0+           (a64-abi-val :result 0) "return register (DEFABI :results)")
(defconstant +a64-ip0+            (a64-abi-val :reserved :veneer 0) "X16: emitter scratch 0 (DEFABI :reserved :veneer 0)")
(defconstant +a64-ip1+            (a64-abi-val :reserved :veneer 1) "X17: emitter scratch 1 (DEFABI :reserved :veneer 1)")
(defconstant +a64-t0+             (a64-abi-val :temp 1) "X9: volatile scratch 0 (link cell / dense-table temp, DEFABI)")
(defconstant +a64-t1+             (a64-abi-val :temp 2) "X10: volatile scratch 1 (entry / guard acc / sched acc, DEFABI)")
(defconstant +a64-t2+             (a64-abi-val :temp 3) "X11: volatile scratch 2 (key / guard tmp / sched tmp, DEFABI)")
(defconstant +a64-t3+             (a64-abi-val :temp 4) "X12: volatile scratch 3 (slot / bulk tmp, DEFABI)")
(defconstant +a64-t4+             (a64-abi-val :temp 5) "X13: volatile scratch 4 (table base / bulk count, DEFABI)")
(defconstant +a64-t5+             (a64-abi-val :temp 6) "X14: volatile scratch 5 (guest PC / bulk byte, DEFABI)")
(defconstant +a64-t6+             (a64-abi-val :temp 7) "X15: volatile scratch 6 (chain record, DEFABI)")
(defconstant +a64-s0+             (a64-abi-val :saved 0) "X19: first callee-saved register (DEFABI :callee-saved)")
(defconstant +a64-s1+             (a64-abi-val :saved 1) "X20: second callee-saved register (DEFABI :callee-saved)")
(defconstant +a64-frame-size+     (a64-abi-val :frame :size))
(defconstant +a64-frame-slots+    (a64-abi-val :frame-slots))
(defconstant +a64-chain-slot-idx+ (a64-abi-val :chain-idx))
(defconstant +a64-arg-frame-size+ (a64-abi-val :cframe :size))
(defconstant +a64-arg-save-idx+   (a64-abi-val :cframe-idx))

;;; ---- scalar glue plans   --------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-form-word (tile rd vals)
    (rec-form-word 'a64w (a64-enc-insn (getf tile :insn)) tile :rd rd vals))

  (defparameter *a64-glue-forms* (make-hash-table :test 'equal))

  (defun a64-glue-form (name operands kinds body &rest options)
    "a single proved form for operands that the emitter has already placed"
    (let ((key (list name operands kinds body options)))
      (or (gethash key *a64-glue-forms*)
          (let ((p (apply #'isel:proved-glue-plan name (isel::isel-host :a64) 64
                          :operands operands :kinds kinds :body body options)))
            (setf (gethash key *a64-glue-forms*) (isel::a64-tile-of (second p)))))))

  (defun a64-cc-word (tile a b)
    "the flag producer for either a branch or a value"
    `(a64w ,(getf tile :insn) :rd 31 :rn ,a
           ,@(if (fifth (getf tile :op)) `(:sh 0 :imm12 ,b) `(:rm ,b :shift 0 :imm6 0))))

  (defun a64-consumer-word (tile r args)
    (let ((code (getf tile :cond)))
      `(a64w ,(getf tile :consumer) :rd ,r
             ,@(if (eq (sixth (getf tile :op)) :cset)
                   `(:rn 31 :rm 31 :cond ,(logxor code 1))
                   `(:rn ,(third args) :rm ,(fourth args) :cond ,code)))))

  (defun a64-fcc-word (tile a b)
    "the scalar FP flag producer (FCMP Sn/Dn, Sm/Dm)"
    `(a64w ,(getf tile :insn) :ftype ,(getf tile :ftype) :rn ,a :rm ,b))

  (defun a64-fconsumer-word (tile r args)
    "the consumer of a scalar FP comparison: CSET (CSINC Xd, XZR, XZR, inv) or FCSEL Sd/Dd"
    (let ((code (getf tile :cond)))
      (if (eq (fourth (getf tile :op)) :cset)
          `(a64w ,(getf tile :consumer) :rd ,r :rn 31 :rm 31 :cond ,(logxor code 1))
          `(a64w ,(getf tile :consumer) :ftype ,(getf tile :ftype) :rd ,r
                 :rn ,(third args) :rm ,(fourth args) :cond ,code))))

  (defun a64-compare-tile (name width)
    (let ((p (isel:proved-glue-plan name (isel::isel-host :a64) 64 :width width)))
      (unless (and (eq (car p) :op) (consp (second p)) (eq (first (second p)) :cc)
                   (eq (sixth (second p)) :cset)
                   (equal (cddddr p) '((:leaf (:reg isel::a)) (:leaf (:reg isel::b)))))
        (error "A64 branch needs a register comparison: ~S" p))
      (isel::a64-tile-of (second p))))

  (defparameter *a64-comparisons*
    (loop for w in '(32 64) append
      (loop for name in '(:eq :ltu :lt) collect (list name w (a64-compare-tile name w)))))

  (defun a64-comparison (name width)
    (or (third (find-if (lambda (c) (and (eq name (first c)) (= width (second c)))) *a64-comparisons*))
        (error "no A64 comparison ~S at ~D bits" name width))))

(defmacro a64-cond (name)
  "A64 4-bit condition code for NAME (:eq :ne :hs :lo :hi :ls :ge :lt), derived from proved A64 comparisons and DEFREGS NZCV"
  (ecase name
    (:eq (getf (a64-comparison :eq 64) :cond))
    (:ne (logxor (getf (a64-comparison :eq 64) :cond) 1))
    (:lo (getf (a64-comparison :ltu 64) :cond))
    (:hs (logxor (getf (a64-comparison :ltu 64) :cond) 1))
    (:lt (getf (a64-comparison :lt 64) :cond))
    (:ge (logxor (getf (a64-comparison :lt 64) :cond) 1))
    ((:hi :ls) (or (position (symbol-name name) isel::*a64-cond-names* :key #'symbol-name :test #'string=)
                   (error "a64-cond: no ~A in *a64-cond-names*" name)))))

(defmacro a64-branch-if (name width a b &optional invert)
  "B.cond consumes the flags directly in place of the plan's CSET"
  (let ((tile (a64-comparison name width)))
    `(progn (rec-a64 ,(a64-cc-word tile a b))
            (rec-a64-bcond ,(logxor (getf tile :cond) (if invert 1 0))))))

(defmacro a64-copy-word (dst src)
  ;; A register leaf already has a value. Constrain the copy to read zero from XZR.
  (let ((tile (a64-glue-form :move '(0 (:reg isel::a)) '(:i64 :i64) '(logior 0 (:reg isel::a)))))
    (a64-form-word tile dst (list '+a64-zr+ src))))

(defmacro a64-add-word (width dst src value &optional subtract register)
  "a signed increment split by sign and by whether its magnitude fits the immediate field"
  (let* ((x '(:reg isel::a)) (imm 'isel::imm)
         (y (if register `(sext 32 ,imm) imm))
         (body `(wrap ,width (,(if subtract '- '+) ,x ,y)))
         (tile (a64-glue-form :add-imm (list x y) (if register '(:i64 :i64) '(:i64 (:imm 12 :zext)))
                              body :width width :fields (list (cons imm (if register 32 12)))
                              :bindings (and subtract `((,imm . (- ,imm)))))))
    (a64-form-word tile dst (list src value))))

(defmacro a64-wide-word (mode r k h)
  "prove each halfword slot, then use the common encoding with the run-time slot number"
  (let ((v 'isel::imm) (old '(:reg isel::a)) (insn nil))
    (dotimes (slot 4)
      (let* ((pos (* 16 slot))
             (piece (if (zerop pos) v `(ash ,v ,pos)))
             (body (ecase mode
                     (:zero (if (zerop pos) v `(wrap 64 ,piece)))
                     (:ones `(wrap 64 (lognot ,piece)))
                     (:keep `(wrap 64 (dpb ,v (byte 16 ,pos) ,old)))))
             (tile (a64-glue-form :const (if (eq mode :keep) (list old v) (list v))
                                  (if (eq mode :keep) '(:i64 (:imm 16 :zext)) '((:imm 16 :zext)))
                                  body :fields '((isel::imm . 16)) :bindings `((,v . ,body)))))
        (when (and insn (not (eq insn (getf tile :insn))))
          (error "no common encoding for the halfwords of ~S" mode))
        (setq insn (getf tile :insn))))
    `(a64w ,insn :rd ,r :hw ,k :imm16 ,h)))

(defun rec-mov (dst src)
  "host register DST = SRC (ORR Xd, XZR, Xm)"
  (declare (type u8 dst src))
  (unless (= dst src)
    (rec-a64 (a64-copy-word dst src)))
  nil)

(defun rec-mov-imm (r v)
  "host register R = the 64-bit V: a MOVZ (or a MOVN where more halfwords are all ones than zero) and a MOVK
   for each other halfword it leaves wrong"
  (declare (type u8 r) (type u64 v))
  (let ((zeros 0) (ones 0) (first 1))
    (declare (type u8 zeros ones first))
    (dotimes (k 4)
      (let ((h (ldb (byte 16 (* 16 k)) v)))
        (when (= h 0) (setq zeros (1+ zeros)))
        (when (= h #xFFFF) (setq ones (1+ ones)))))
    (let ((fill (if (> ones zeros) #xFFFF 0)))
      (declare (type u16 fill))
      (dotimes (k 4)
        (let ((h (ldb (byte 16 (* 16 k)) v)))
          (when (or (/= h fill) (and (= first 1) (= k 3)))
            (cond ((= first 0) (rec-a64 (a64-wide-word :keep r k h)))
                  ((= fill 0) (rec-a64 (a64-wide-word :zero r k h)))
                  (t (rec-a64 (a64-wide-word :ones r k (logxor h #xFFFF)))))
            (setq first 0))))))
  nil)

;;; Guest offsets are W registers (UXTW). Context offsets use the full X register or a scaled imm12.
;;; Both spaces use the same load and store family, but only the guest uses the table's memory model.

(defmacro a64-access (size load r base offset mode)
  (labels ((word (insn)
             (if (member mode '(:scaled :unscaled))
                 (let ((name (symbol-name insn)))
                   (unless (string= "-REG" (subseq name (- (length name) 4)))
                     (error "no ~(~A~) form for ~S" mode insn))
                   `(a64w ,(intern (concatenate 'string (subseq name 0 (- (length name) 4)) (if (eq mode :scaled) "-UIMM" "-UNSCALED"))
                                   :isa.a64)
                          :rt ,r :rn ,base ,(if (eq mode :scaled) :imm12 :imm9) ,offset))
                 `(a64w ,insn :rt ,r :rn ,base :rm ,offset :option ,(ecase mode (:guest 2) (:context 3)) :s 0))))
    `(rec-a64
      (case ,size
        ,@(loop for (w read write) in isel::*a64-memory-forms*
                collect `(,(if (= w 64) t (if (eq mode :guest) w (/ w 8)))
                          (if (= ,load 1) ,(word read) ,(word write))))))))

(defun rec-a64-base-mem (size load r base off)
  "a load (LOAD 1) or store of SIZE bytes of register R at [BASE + OFF]: the form with a scaled 12-bit offset, the one
   with a signed byte offset of 9 bits, else the offset in a register"
  (declare (type u8 size load r base) (type (signed-byte 64) off))
  (let ((scale (case size (1 0) (2 1) (4 2) (t 3))))
    (declare (type u8 scale))
    (cond ((and (>= off 0) (= (logand off (1- size)) 0) (< (ash off (- scale)) 4096))
           (a64-access size load r base (ash off (- scale)) :scaled))
          ((and (>= off -256) (< off 256)) (a64-access size load r base (logand off 511) :unscaled))
          (t (let ((addr (if (or (= base +a64-ip0+) (and (= load 0) (= r +a64-ip0+))) +a64-ip1+ +a64-ip0+)))
               (declare (type u8 addr))
               (rec-mov-imm addr (wrap 64 off))
               (a64-access size load r base addr :context)))))
  nil)

(defun rec-a64-ctx (size load r off)
  (declare (type u8 size load r) (type u32 off))
  (rec-a64-base-mem size load r (rec-reg :context) off))

(defmacro a64-narrow (dst src width)
  `(rec-a64 (a64w ubfm-64 :rd ,dst :rn ,src :n 1 :immr 0 :imms (- ,width 1))))

(defmacro a64-insert (dst src pos width)
  `(rec-a64 (a64w bfm-32 :rd ,dst :rn ,src :immr (logand (- 32 ,pos) 31) :imms (- ,width 1))))

(define-rec-state rec-a64-ctx a64-narrow a64-insert +a64-ip0+ +a64-ip1+)

;;; ---- guest memory: [membase + the 32-bit address] ------------------------------------------------

(defun rec-a64-shift7 (left rd rn rm)
  "Xrd = Xrn shifted left (LEFT 1) or right by Xrm's low 7 bits, 0 for 64 or more: LSLV/LSRV into IP1 (modulo 64),
   IP0 = bit 6 of Xrm minus 1 (0 past 63, all ones below), then AND; RD may be RN or RM, read before it is written"
  (declare (type u8 left rd rn rm))
  (rec-a64 (if (= left 1) (a64w lslv-64 :rd +a64-ip1+ :rn rn :rm rm) (a64w lsrv-64 :rd +a64-ip1+ :rn rn :rm rm)))
  (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn rm :n 1 :immr 6 :imms 6))
  (rec-a64 (a64-add-word 64 +a64-ip0+ +a64-ip0+ 1 t))
  (rec-a64 (a64w and-log-shift-64 :rd rd :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0)))

(defun rec-a64-rev16 (dst src)
  "REV16 Wdst, Wsrc: each halfword's two bytes swapped"
  (declare (type u8 dst src))
  (rec-a64 (a64w rev16-int-32 :rd dst :rn src)))

(defun rec-a64-rev32 (dst src)
  "REV Wdst, Wsrc: reverse the 4 bytes of a 32-bit word"
  (declare (type u8 dst src))
  (rec-a64 (a64w rev-32 :rd dst :rn src)))

(defun rec-a64-rev64 (dst src)
  "REV Xdst, Xsrc: reverse the 8 bytes of a 64-bit doubleword (opc=11, bit 10 set)"
  (declare (type u8 dst src))
  (rec-a64 (logior (a64w rev-64 :rd dst :rn src) (ash 1 10))))

(defun rec-a64-bswap (width dst src)
  "byte-swap WIDTH bits (16, 32, or 64) of SRC into DST"
  (declare (type u32 width) (type u8 dst src))
  (case width
    (16 (rec-a64-rev16 dst src))
    (32 (rec-a64-rev32 dst src))
    (64 (rec-a64-rev64 dst src)))
  nil)

(defun rec-a64-mem (load width r addr)
  "a load (LOAD 1, zero-extended) or store of WIDTH bits of register R at guest address register ADDR (its low
   32 bits): [membase, Waddr, UXTW]"
  (declare (type u8 load width r addr))
  (a64-access width load r (rec-reg :membase) addr :guest)
  nil)

;;; ---- branches inside the block -------------------------------------------------------------------

(defun rec-a64-b (target)
  "B to TARGET, an offset in the block"
  (declare (type u32 target))
  (rec-a64 (a64w b-uncond :imm26 (ash (wrap 28 (- target *rec-pos*)) -2))))

(defun rec-emit-jmp (target)
  "a branch to TARGET in the block"
  (declare (type u32 target))
  (rec-a64-b target))

(define-rec-reloc-patcher :a64 isa.a64::a64)

(defun rec-a64-bcond (cond)
  "B.COND with its target left for REC-PATCH-REL32 -> where it ends"
  (declare (type u8 cond))
  (rec-a64 (a64w b-cond :cond cond :imm19 0))
  *rec-pos*)

;;; ---- the frame (derived from DEFABI via ABI-FRAME-LAYOUT) -------------------------------------------

(defmacro rec-a64-emit-callee-saves (store-p)
  "emit STP (STORE-P true, ascending) or LDP (descending) pairs for every callee-saved register in DEFABI"
  (let* ((lay (a64-frame))
         (base (getf lay :save-base))
         (step (getf lay :slot-bytes))
         (regs (getf lay :save-regs))
         (pairs (loop for tail on regs by #'cddr
                      for off from base by (* 2 step)
                      collect (list (first tail) (second tail) (ash off -3)))))
    `(progn
       ,@(loop for (r1 r2 idx) in (if store-p pairs (reverse pairs))
               collect (if r2
                           (if store-p
                               `(rec-a64 (a64w stp-64-off :rt ,r1 :rt2 ,r2 :rn +a64-zr+ :imm7 ,idx))
                               `(rec-a64 (a64w ldp-64-off :rt ,r1 :rt2 ,r2 :rn +a64-zr+ :imm7 ,idx)))
                           (if store-p
                               `(rec-a64 (a64w str-64-uimm :rt ,r1 :rn +a64-zr+ :imm12 ,idx))
                               `(rec-a64 (a64w ldr-64-uimm :rt ,r1 :rn +a64-zr+ :imm12 ,idx))))))))

(defun rec-emit-pops ()
  "undo the entry's frame: restore callee-saved registers and FP/LR pair"
  (rec-a64-emit-callee-saves nil)
  (rec-a64 (a64w ldp-64-post :rt +a64-fp+ :rt2 +a64-lr+ :rn +a64-zr+ :imm7 +a64-frame-slots+))
  nil)

(defun rec-fp-reset-word ()
  "the host's reset FP control register value (FPCR 0 on A64)"
  0)

(defun rec-fp-mode-load (word)
  "load FPCR with the 32-bit control word WORD: fixed 3 words (12 bytes: MOVZ, MOVK, MSR FPCR, X16)"
  (declare (type u32 word))
  (rec-a64 (a64-wide-word :zero +a64-ip0+ 0 (ldb (byte 16 0) word)))
  (rec-a64 (a64-wide-word :keep +a64-ip0+ 1 (ldb (byte 16 16) word)))
  (rec-a64 (a64w msr-reg :o0 1 :op1 3 :crn 4 :crm 4 :op2 0 :rt +a64-ip0+))
  nil)

(define-rec-fixed-frame
  :a0 +a64-a0+ :a1 +a64-a1+
  :chain-epilogue (progn
                    (rec-a64 (a64w ldr-64-uimm :rt +a64-ip0+ :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
                    (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn +a64-ip0+ :imm12 0))
                    (rec-a64 (a64w add-addsub-shift-32 :rd +a64-ret0+ :rn +a64-ret0+ :rm +a64-ip1+ :shift 0 :imm6 0)))
  :fp-epilogue (when (rec-fp-chain-own-p)
                 (rec-fp-mode-load (rec-fp-reset-word)))
  :ret-insn (rec-a64 (a64w ret :rn +a64-lr+))
  :save-frame (progn
                (rec-a64 (a64w stp-64-pre :rt +a64-fp+ :rt2 +a64-lr+ :rn +a64-zr+ :imm7 (wrap 7 (- +a64-frame-slots+))))
                (when (= *rec-chain* 1) (rec-a64 (a64w str-64-uimm :rt +a64-a2+ :rn +a64-zr+ :imm12 +a64-chain-slot-idx+)))
                (rec-a64-emit-callee-saves t))
  :after-save-k (when (rec-fp-chain-own-p)
                  (rec-fp-mode-load *rec-fp-chain-word*)))

(defmacro a64-skip () '(rec-a64 (a64w b-uncond :imm26 0)))

(defun rec-mov-u32 (dst src)
  "32-bit zero-extending register move Wdst = Wsrc"
  (declare (type u8 dst src))
  (rec-a64 (a64w orr-log-shift-32 :rd dst :rn +a64-zr+ :rm src :shift 0 :imm6 0)))

(defun rec-a64-logimm32-encode (m)
  "encode any 32-bit circular 1-run mask M (0 < M < #xFFFFFFFF) as (immr << 6) | imms for A64 N=0 logical
   immediates, or #xFFFF when M is not a single circular 32-bit run"
  (declare (type u32 m))
  (cond
    ((or (= m 0) (= m #xFFFFFFFF)) #xFFFF)
    ((rec-contig32-p m)
     (let* ((lo (- (integer-length (rec-lowbit32 m)) 1))
            (ones (logcount m))
            (immr (logand (- 32 lo) 31))
            (imms (1- ones)))
       (declare (type u8 lo ones immr imms))
       (logior (ash immr 6) imms)))
    ((rec-contig32-p (logxor m #xFFFFFFFF))
     (let* ((inv (logxor m #xFFFFFFFF))
            (zhi (- (integer-length inv) 1))
            (lo (logand (1+ zhi) 31))
            (ones (- 32 (logcount inv)))
            (immr (logand (- 32 lo) 31))
            (imms (1- ones)))
       (declare (type u32 inv) (type u8 zhi lo ones immr imms))
       (logior (ash immr 6) imms)))
    (t #xFFFF)))

(defun rec-a64-and-mask (dst src mask)
  "Wdst = Wsrc & MASK (zero-extended to 64 bits): 1 word (MOV / AND-imm) for 0, #xFFFFFFFF, or any
   circular 32-bit 1-run (e.g. #x001FFFFF, #x1FFFFFFF, #xDFFFFFFF), else mov-imm + AND"
  (declare (type u8 dst src) (type u32 mask))
  (let ((enc (if (= dst +a64-zr+) #xFFFF (rec-a64-logimm32-encode mask))))
    (declare (type u16 enc))
    (cond
      ((= mask 0) (rec-mov-u32 dst +a64-zr+))
      ((= mask #xFFFFFFFF) (rec-mov-u32 dst src))
      ((/= enc #xFFFF)
       (rec-a64 (a64w and-log-imm-32 :rd dst :rn src :n 0 :immr (ash enc -6) :imms (logand enc 63))))
      (t
       (rec-mov-imm +a64-ip1+ mask)
       (rec-a64 (a64w and-log-shift-32 :rd dst :rn src :rm +a64-ip1+ :shift 0 :imm6 0)))))
  nil)

(defun rec-emit-branch-select (r off target past indirect)
  (declare (type u8 r indirect) (type u32 off target past))
  (rec-a64-ctx 4 1 r off)
  (when (= indirect 0)
    (rec-a64 (a64w subs-addsub-imm-32 :rd +a64-zr+ :rn r :imm12 0 :sh 0))
    (rec-mov-imm +a64-ip0+ target)
    (rec-mov-imm +a64-ip1+ past)
    (rec-a64 (a64w csel-32 :rd r :rn +a64-ip0+ :rm +a64-ip1+ :cond (a64-cond :ne))))
  nil)

(defun rec-emit-end-pc-step (r bytes mask)
  (declare (type u8 r bytes) (type u32 mask))
  (rec-a64 (a64-add-word 32 r r bytes))
  (unless (= mask 0) (rec-a64-and-mask r r mask))
  nil)

(defun rec-emit-add-reg3 (dst a b width)
  (declare (type u8 dst a b width))
  (when (= width 32)
    (rec-a64 (a64w add-addsub-shift-32 :rd dst :rn a :rm b :shift 0 :imm6 0))
    t))

(defun rec-emit-stack-add (h off)
  "OFF is the guest's signed increment in a 32-bit word"
  (declare (type u8 h) (type u32 off))
  (cond ((< off 4096) (rec-a64 (a64-add-word 64 h h off)))
        ((> off #xfffff000) (rec-a64 (a64-add-word 64 h h (wrap 32 (- off)) t)))
        (t (rec-mov-imm +a64-ip0+ (wrap 64 (sext 32 off)))
           (rec-a64 (a64-add-word 64 h h +a64-ip0+ nil t)))))

(defun rec-emit-stack-access (h load width r off)
  (declare (type u8 h load width r) (type (signed-byte 32) off))
  (let ((size (rec-slot-bytes width)))
    (if (and (>= off 0) (= (logand off (1- size)) 0) (< off (* size 4096)))
        (a64-access size load r h (ash off (case size (1 0) (2 -1) (4 -2) (t -3))) :scaled)
        (progn (rec-mov-imm +a64-ip0+ (wrap 64 off))
               (a64-access size load r h +a64-ip0+ :context)))))

(defun rec-a64-addsub-imm32 (op dst src imm tmp)
  "32-bit ADD (OP 0), SUB (OP 1), or SUBS/CMP (OP 2) of SRC and IMM into DST: 1 word for 12-bit imm or
   12-bit LSL #12, else mov-imm into TMP + shifted-register form"
  (declare (type u8 op dst src tmp) (type u32 imm))
  (cond
    ((< imm 4096)
     (rec-a64 (case op
                (0 (a64w add-addsub-imm-32 :rd dst :rn src :sh 0 :imm12 imm))
                (1 (a64w sub-addsub-imm-32 :rd dst :rn src :sh 0 :imm12 imm))
                (t (a64w subs-addsub-imm-32 :rd dst :rn src :sh 0 :imm12 imm)))))
    ((and (= (logand imm #xFFF) 0) (< (ash imm -12) 4096))
     (rec-a64 (case op
                (0 (a64w add-addsub-imm-32 :rd dst :rn src :sh 1 :imm12 (ash imm -12)))
                (1 (a64w sub-addsub-imm-32 :rd dst :rn src :sh 1 :imm12 (ash imm -12)))
                (t (a64w subs-addsub-imm-32 :rd dst :rn src :sh 1 :imm12 (ash imm -12))))))
    (t (rec-mov-imm tmp imm)
       (rec-a64 (case op
                  (0 (a64w add-addsub-shift-32 :rd dst :rn src :rm tmp :shift 0 :imm6 0))
                  (1 (a64w sub-addsub-shift-32 :rd dst :rn src :rm tmp :shift 0 :imm6 0))
                  (t (a64w subs-addsub-shift-32 :rd dst :rn src :rm tmp :shift 0 :imm6 0))))))
  nil)

(defun rec-a64-sub-imm32 (dst src imm)
  "Wdst = Wsrc - IMM (zero-extended): 1 word for 0, #x80000000 (EOR-imm), 12-bit imm, or 12-bit LSL #12"
  (declare (type u8 dst src) (type u32 imm))
  (cond
    ((= imm 0) (rec-mov-u32 dst src))
    ((and (= imm #x80000000) (/= dst +a64-zr+))
     (rec-a64 (a64w eor-log-imm-32 :rd dst :rn src :n 0 :immr 1 :imms 0)))
    (t (rec-a64-addsub-imm32 1 dst src imm +a64-ip1+)))
  nil)

(defun rec-a64-cmp-imm32 (src imm)
  "CMP Wsrc, IMM: 1 word for 12-bit imm or 12-bit LSL #12 (e.g. #x00200000, #x00800000)"
  (declare (type u8 src) (type u32 imm))
  (rec-a64-addsub-imm32 2 +a64-zr+ src imm +a64-ip1+))

(defun rec-emit-mask-u32 (dst src mask)
  "Wdst = Wsrc & MASK"
  (declare (type u8 dst src) (type u32 mask))
  (rec-a64-and-mask dst src mask))

(defun rec-emit-sext32-guard (k0 k1)
  "branch out unless X_K0 holds a sign-extended 32-bit value (using X_K1 as scratch)"
  (declare (type u8 k0 k1))
  (rec-a64 (a64w sbfm-64 :rd k1 :rn k0 :n 1 :immr 0 :imms 31))
  (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn k0 :rm k1 :shift 0 :imm6 0))
  (rec-a64-bcond (a64-cond :ne)))

(defun rec-emit-cmp-u32-branch (r imm cond)
  "compare 32-bit unsigned Wr against IMM and branch when COND holds (0: <, 1: >=, 2: >)"
  (declare (type u8 r cond) (type u32 imm))
  (rec-a64-cmp-imm32 r imm)
  (rec-a64-bcond (case cond (0 (a64-cond :lo)) (1 (a64-cond :hs)) (t (a64-cond :hi)))))

(defun rec-a64-test-u32 (r mask nz)
  "branch out when (Wr & MASK) != 0 (NZ 1) or == 0 (NZ 0): CBNZ/CBZ for #xFFFFFFFF, TST-imm + B.cond for
   any circular 32-bit 1-run, else mov-imm + TST + B.cond"
  (declare (type u8 r nz) (type u32 mask))
  (let ((enc (rec-a64-logimm32-encode mask))
        (cc (if (= nz 1) (a64-cond :ne) (a64-cond :eq))))
    (declare (type u16 enc) (type u8 cc))
    (cond
      ((= mask #xFFFFFFFF)
       (rec-a64 (if (= nz 1) (a64w cbnz-32 :rt r :imm19 0) (a64w cbz-32 :rt r :imm19 0)))
       *rec-pos*)
      ((/= enc #xFFFF)
       (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn r :n 0 :immr (ash enc -6) :imms (logand enc 63)))
       (rec-a64-bcond cc))
      (t
       (rec-mov-imm +a64-ip1+ mask)
       (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn r :rm +a64-ip1+ :shift 0 :imm6 0))
       (rec-a64-bcond cc)))))

(defun rec-emit-test-u32-nz (r mask)
  "branch out when (Wr & MASK) != 0"
  (declare (type u8 r) (type u32 mask))
  (rec-a64-test-u32 r mask 1))

(defun rec-emit-test-u32-z (r mask)
  "branch out when (Wr & MASK) == 0"
  (declare (type u8 r) (type u32 mask))
  (rec-a64-test-u32 r mask 0))

(defun rec-emit-shl64-imm (dst src n)
  "Xdst = Xsrc << N (1 <= N <= 63)"
  (declare (type u8 dst src n))
  (rec-a64 (a64w ubfm-64 :rd dst :rn src :n 1 :immr (logand (- 64 n) 63) :imms (- 63 n)))
  nil)

(defun rec-emit-shr64-imm (dst src n)
  "Xdst = Xsrc >> N logical (1 <= N <= 63)"
  (declare (type u8 dst src n))
  (rec-a64 (a64w ubfm-64 :rd dst :rn src :n 1 :immr n :imms 63))
  nil)

(defun rec-emit-or64 (dst a b)
  "Xdst = Xa | Xb"
  (declare (type u8 dst a b))
  (rec-a64 (a64w orr-log-shift-64 :rd dst :rn a :rm b :shift 0 :imm6 0))
  nil)

(defun rec-emit-add64 (dst a b)
  "Xdst = Xa + Xb"
  (declare (type u8 dst a b))
  (rec-a64 (a64w add-addsub-shift-64 :rd dst :rn a :rm b :shift 0 :imm6 0))
  nil)

(defun rec-emit-u64-nz (r)
  "branch out when Xr != 0"
  (declare (type u8 r))
  (rec-a64 (a64w cbnz-64 :rt r :imm19 0))
  *rec-pos*)

(define-rec-guest-guards
  :ctx rec-a64-ctx :base-mem rec-a64-base-mem :ip0 +a64-ip0+ :acc +a64-t1+ :tmp +a64-t2+ :a0 +a64-a0+ :a1 +a64-a1+
  :sub-imm32-in-place (rec-a64-sub-imm32 dst dst base)
  :sub-imm32-copy (rec-a64-sub-imm32 dst src base)
  :sub-imm32-gpr (rec-a64-sub-imm32 +a64-t2+ +a64-t2+ base)
  :add-base-u32 (rec-a64 (a64w add-addsub-ext-64 :rd h :rn base :rm +a64-ip0+ :option 2 :imm3 0))
  :code-line-sub (rec-a64-sub-imm32 k addr base)
  :code-line-shr (rec-a64 (a64w ubfm-32 :rd k :rn k :n 0 :immr shift :imms 31))
  :code-line-load-bnz (progn (a64-access 8 1 +a64-ip0+ l k :guest)
                             (rec-a64 (a64w cbnz-32 :rt +a64-ip0+ :imm19 0))
                             *rec-pos*)
  :stack-sub64 (rec-a64 (a64w sub-addsub-shift-64 :rd k :rn h :rm membase :shift 0 :imm6 0))
  :stack-shr64 (rec-a64 (a64w ubfm-64 :rd k :rn k :n 1 :immr shift :imms 63))
  :stack-load-bnz (progn (a64-access 1 1 +a64-ip0+ l k :context)
                         (rec-a64 (a64w cbnz-32 :rt +a64-ip0+ :imm19 0))
                         *rec-pos*)
  :xor64 (rec-a64 (a64w eor-log-shift-64 :rd +a64-t1+ :rn +a64-t1+ :rm +a64-t2+ :shift 0 :imm6 0))
  :xor3 (rec-a64 (a64w eor-log-shift-64 :rd dst :rn a :rm b :shift 0 :imm6 0))
  :or64 (rec-a64 (a64w orr-log-shift-64 :rd +a64-t1+ :rn +a64-t1+ :rm +a64-t2+ :shift 0 :imm6 0))
  :guard-finish (progn (rec-a64 (a64w cbnz-64 :rt +a64-t1+ :imm19 0)) *rec-pos*)
  :save-cell-chain (rec-a64 (a64w stp-64-pre :rt +a64-t0+ :rt2 +a64-t6+ :rn +a64-zr+ :imm7 #x7E))
  :cell-index-shift (progn (rec-a64 (a64w sub-addsub-shift-64 :rd +a64-a1+ :rn +a64-t0+ :rm +a64-ip0+ :shift 0 :imm6 0))
                           (rec-a64 (a64w ubfm-64 :rd +a64-a1+ :rn +a64-a1+ :n 1 :immr 5 :imms 63)))
  :restore-cell-chain (rec-a64 (a64w ldp-64-post :rt +a64-t0+ :rt2 +a64-t6+ :rn +a64-zr+ :imm7 2))
  :fp-wrap-p t
  :guard-call-bnz (progn (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn +a64-ret0+ :n 0 :immr 0 :imms 7))
                         (rec-a64-bcond (a64-cond :ne))))

(defun rec-a64-ram-mem (load width r addr bswap)
  "guest RAM load (LOAD 1) or store of WIDTH bits (8/16/32/64) of R at [membase + ADDR], optional BSWAP"
  (declare (type u8 load r addr bswap) (type u32 width))
  (if (= load 1)
      (progn (rec-a64-mem 1 width r addr)
             (when (= bswap 1) (rec-a64-bswap width r r)))
      (let ((val r))
        (declare (type u8 val))
        (when (and (= bswap 1) (> width 8))
          (rec-a64-bswap width +a64-ip1+ r)
          (setq val +a64-ip1+))
        (rec-a64-mem 0 width val addr)))
  nil)

(define-rec-ram-mem
  :read-small ((rec-a64-ram-mem 1 width k0 k1 bswap))
  :read-128 ((rec-a64-mem 1 64 k0 k1)
             (rec-a64 (a64-add-word 32 k1 k1 8))
             (rec-a64-mem 1 64 k1 k1)
             (rec-state-out high 64 k1))
  :write-small ((rec-a64-ram-mem 0 width v k1 bswap))
  :write-128 ((rec-a64-mem 0 64 v k1)
              (rec-a64-ctx 8 1 v high)
              (rec-a64 (a64-add-word 32 k1 k1 8))
              (rec-a64-mem 0 64 v k1))
  :window-body (progn
                 (let ((b (wrap 32 base)))
                   (declare (type u32 b))
                   (if (= b 0)
                       (rec-mov-u32 +a64-ip0+ idx)
                       (rec-a64-addsub-imm32 0 +a64-ip0+ idx b +a64-ip0+)))
                 (rec-a64-ram-mem (- 1 store) width r +a64-ip0+ bswap))
  :host-store-body (let ((val r))
                     (declare (type u8 val))
                     (when (and (= bswap 1) (> width 8))
                       (rec-a64-bswap width +a64-ip1+ r)
                       (setq val +a64-ip1+))
                     (a64-access (ash width -3) 0 val ptr 0 :scaled)))

(defun rec-emit-state-branch-zero (off width nz)
  (declare (type u32 off) (type u8 width nz))
  (rec-a64-ctx (rec-slot-bytes width) 1 +a64-ip1+ off)
  (rec-a64 (if (= nz 1) (a64w cbnz-32 :rt +a64-ip1+ :imm19 0)
               (a64w cbz-32 :rt +a64-ip1+ :imm19 0)))
  *rec-pos*)

(define-rec-block-exit +a64-ret0+ a64-skip)

;;; ---- links between blocks (hosts.lisp): a linked block's normal exit goes straight on to the next ----------
;;; X15 holds the chain record and X9 the cell, both scratch at a block's end (every alias stored); the record's
;;; fields: total (u32 at 0), left (u32 at 4), the cell returned from (u64 at 8), native (u32 at 16); a cell's:
;;; entry (u64 at 0), guest pc (u64 at 8), length (u32 at 16).

(defun rec-a64-imm64-fixed (r v)
  "MOVZ and three MOVKs: R = V in four words whatever V is, so that rec-cell-repatch can rewrite them"
  (declare (type u8 r) (type u64 v))
  (rec-a64 (a64-wide-word :zero r 0 (ldb (byte 16 0) v)))
  (dotimes (k 3) (rec-a64 (a64-wide-word :keep r (1+ k) (ldb (byte 16 (* 16 (1+ k))) v)))))

(define-rec-cell-repatch 16 +a64-t0+ rec-a64-imm64-fixed)

(defun rec-a64-record-add (off v sub)
  "the chain record's u32 at OFF (+a64-t6+) plus V, or minus it when SUB is 1 (elided when V = 0)"
  (declare (type u32 off v) (type u8 sub))
  (unless (= v 0)
    (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn +a64-t6+ :imm12 (ash off -2)))
    (if (< v 4096)
        (rec-a64 (if (= sub 1) (a64-add-word 32 +a64-ip1+ +a64-ip1+ v t)
                     (a64-add-word 32 +a64-ip1+ +a64-ip1+ v)))
        (progn (rec-mov-imm +a64-t1+ v)
               (rec-a64 (if (= sub 1) (a64-add-word 32 +a64-ip1+ +a64-ip1+ +a64-t1+ t t)
                            (a64-add-word 32 +a64-ip1+ +a64-ip1+ +a64-t1+ nil t)))))
    (rec-a64 (a64w str-32-uimm :rt +a64-ip1+ :rn +a64-t6+ :imm12 (ash off -2))))
  nil)

(define-rec-slot8-guards
  :slot8-nz (progn (rec-a64-ctx 1 1 +a64-t1+ off)
                   (rec-a64 (a64w cbnz-32 :rt +a64-t1+ :imm19 0))
                   *rec-pos*)
  :load-neg8 (progn (rec-a64-ctx 1 1 +a64-t1+ off8)
                    (rec-a64 (a64w sub-addsub-shift-32 :rd +a64-t1+ :rn +a64-zr+ :rm +a64-t1+ :shift 0 :imm6 0)))
  :and-mask (progn (rec-a64-ctx 4 1 +a64-t2+ off-mask)
                   (rec-a64 (a64w and-log-shift-32 :rd +a64-t1+ :rn +a64-t1+ :rm +a64-t2+ :shift 0 :imm6 0)))
  :load-stat (rec-a64-ctx 4 1 +a64-t2+ off-stat)
  :or-imm (progn (rec-mov-imm +a64-t3+ imm)
                 (rec-a64 (a64w orr-log-shift-32 :rd +a64-t2+ :rn +a64-t2+ :rm +a64-t3+ :shift 0 :imm6 0)))
  :test-nz (progn (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn +a64-t1+ :rm +a64-t2+ :shift 0 :imm6 0))
                  (rec-a64-bcond (a64-cond :ne))))

(defmacro rec-bulk-dst-reg () '+a64-t1+)
(defmacro rec-bulk-src-reg () '+a64-t2+)
(defmacro rec-bulk-tmp-reg () '+a64-t3+)

(defun rec-emit-bulk-mem (kind dst src fill n)
  "inline bulk fill (KIND 1, byte FILL) or forward copy (KIND 2) of N bytes at physical offsets DST (and SRC)
   in [membase + offset]; for KIND 2 returns the overlap-fail branch patch ((u32)(dst - src) < N), else 0"
  (declare (type u8 kind dst src fill) (type u64 n))
  (let ((ov 0))
    (declare (type u32 ov))
    (when (= kind 2)
      ;; the overlap a forward copy gets wrong (or the same address): (u32)(dst - src) < N
      (rec-a64 (a64w sub-addsub-shift-32 :rd +a64-t3+ :rn dst :rm src :shift 0 :imm6 0))
      (rec-a64-cmp-imm32 +a64-t3+ (wrap 32 n))
      (setq ov (rec-a64-bcond (a64-cond :lo)))
      (rec-a64 (a64w add-addsub-ext-64 :rd src :rn (rec-reg :membase) :rm src :option 2 :imm3 0)))
    (rec-a64 (a64w add-addsub-ext-64 :rd dst :rn (rec-reg :membase) :rm dst :option 2 :imm3 0))
    (unless (= n 0)
      (rec-mov-imm +a64-t4+ n)
      (when (= kind 1) (rec-mov-imm +a64-t5+ fill))
      (let ((loop-at *rec-pos*))
        (declare (type u32 loop-at))
        (when (= kind 2) (rec-a64 (a64w ldrb-post :rt +a64-t5+ :rn src :imm9 1)))
        (rec-a64 (a64w strb-post :rt +a64-t5+ :rn dst :imm9 1))
        (rec-a64 (a64w subs-addsub-imm-64 :rd +a64-t4+ :rn +a64-t4+ :sh 0 :imm12 1))
        (rec-a64 (a64w b-cond :cond (a64-cond :ne) :imm19 (logand (ash (wrap 21 (- loop-at *rec-pos*)) -2) #x7FFFF)))))
    ov))

(defmacro a64-link-epoch-page (off)
  `(progn
     (rec-a64 (a64w ldrb-uimm :rt +a64-t4+ :rn +a64-t0+ :imm12 ,off))
     (rec-a64 (a64w ldr-64-reg :rt +a64-t4+ :rn +a64-t3+ :rm +a64-t4+ :option 3 :s 1))
     (a64-branch-if :ltu 64 +a64-t2+ +a64-t4+)))

(defmacro a64-ras-bz (r) `(progn (rec-a64 (a64w cbz-64 :rt ,r :imm19 0)) *rec-pos*))
(defmacro a64-ras-bne (a b) `(a64-branch-if :eq 64 ,a ,b t))
(defmacro a64-ras-addi (d s i) `(rec-a64 (a64-add-word 64 ,d ,s ,i)))
(defmacro a64-ras-andi (d s m) `(rec-a64 (a64w ubfm-64 :rd ,d :rn ,s :n 1 :immr 0 :imms (1- (integer-length ,m)))))
(defmacro a64-ras-z64 (b o) `(rec-a64-base-mem 8 0 +a64-zr+ ,b ,o))

(defun rec-emit-link (n cost)
  "a linked block's normal end, its pc stored: N added to the chain's total and COST taken from what is left;
   then straight on to the target block's post-prologue chain entry when its cell matches and fits in what is
   left; else return, the cell recorded for the run loop."
  (declare (type u32 n cost))
  (emit-rec-two-way-link
    :begin (progn
             (rec-a64 (a64w ldr-64-uimm :rt +a64-t6+ :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
             (rec-a64-record-add 0 n 0)
             (rec-a64-record-add 4 cost 1)
             (rec-a64-record-add 16 *rec-native-before* 0))
    :zero-ret (rec-mov-imm +a64-ret0+ 0)
    :load-cell (rec-a64-imm64-fixed +a64-t0+ (host-code-link-at *rec-cell-now*))
    :guard-byte (progn
                  (rec-a64-ctx 1 1 +a64-t1+ *rec-chain-guard*)
                  (rec-a64 (a64w cbnz-32 :rt +a64-t1+ :imm19 0))
                  *rec-pos*)
    :step-inst (progn
                 (rec-a64 (a64w ldr-32-uimm :rt +a64-t1+ :rn +a64-t6+ :imm12 10))
                 (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t0+ :rn +a64-t0+ :rm +a64-t1+ :shift 0 :imm6 (rec-inst-cells-shift))))
    :load-pc (progn
               (if (= *rec-pc-bytes* 8)
                   (rec-a64-ctx 8 1 +a64-t5+ (rec-pc-off))
                   (rec-a64-ctx 4 1 +a64-t5+ (rec-pc-off)))
               (when (>= *rec-link-ctx-off* 0)
                 (rec-a64-ctx 8 1 +a64-t1+ *rec-link-ctx-off*)
                 (rec-a64 (a64w eor-log-shift-64 :rd +a64-t5+ :rn +a64-t5+ :rm +a64-t1+ :shift 0 :imm6 0))))
    :load-entry-zero (progn
                       (rec-a64 (a64w ldr-64-uimm :rt +a64-t1+ :rn +a64-t0+ :imm12 0))
                       (rec-a64 (a64w cbz-64 :rt +a64-t1+ :imm19 0))
                       *rec-pos*)
    :test-key (progn
                (rec-a64 (a64w ldr-64-uimm :rt +a64-t2+ :rn +a64-t0+ :imm12 1))
                (a64-branch-if :eq 64 +a64-t2+ +a64-t5+ t))
    :epoch-prep (progn
                  (rec-a64 (a64w ldr-64-uimm :rt +a64-t2+ :rn +a64-t0+ :imm12 3))
                  (rec-a64 (a64w ldr-64-uimm :rt +a64-t3+ :rn +a64-t6+ :imm12 6)))
    :epoch-page a64-link-epoch-page
    :test-short (progn
                  (rec-a64 (a64w ldr-32-uimm :rt +a64-t2+ :rn +a64-t0+ :imm12 4))
                  (rec-a64 (a64w ldr-32-uimm :rt +a64-t3+ :rn +a64-t6+ :imm12 1))
                  (a64-branch-if :ltu 32 +a64-t3+ +a64-t2+))
    :emit-hit (progn
                (rec-a64 (a64-add-word 64 +a64-t1+ +a64-t1+
                                       (+ (rec-a64-chain-entry-off)
                                          (if (rec-fp-chain-own-p) 12 0))))
                (rec-a64 (a64w br :rn +a64-t1+)))
    :advance-way1 (rec-a64 (a64-add-word 64 +a64-t0+ +a64-t0+ 32))
    :store-missed (rec-a64 (a64w str-64-uimm :rt +a64-t0+ :rn +a64-t6+ :imm12 1))
    :probe (rec-emit-link-probe hit)
    :ras (:chain +a64-t6+ :cell +a64-t0+ :pc +a64-t5+ :entry +a64-t1+ :tmp +a64-t2+
          :mem rec-a64-base-mem :bz a64-ras-bz :bne a64-ras-bne
          :add-imm a64-ras-addi :and-imm a64-ras-andi :add rec-emit-add64
          :shl rec-emit-shl64-imm :shr rec-emit-shr64-imm :zero64 a64-ras-z64))
  nil)

;; The table probe (hosts.lisp; x86-64's in emitx86.lisp): a linked exit whose cells name other blocks looks the
;; guest's pc up in block.lisp's table as REC-SLOT does (its home, REC-HOME, then a slot after the other, past other
;; keys and tombstones, to its tag or an empty slot) and goes on into the block it finds as a cell's hit does, where
;; the run loop would: no hook at its start, one instruction at least and no more than is left of the budget.
;;
;; The order: block.lisp writes a block's code (copied and its caches cleaned and invalidated to the point of
;; unification, the region's host_icache_flush, whose last barriers are DSB ISH), then its entry, length and hook,
;; then its tag with a store-release (host-rec-tag-set: __atomic_store_n RELEASE, an STLR). The stub reads the tag
;; with a load-acquire (LDAR), so a tag it finds orders every later load of that slot's fields after it: they hold
;; what was written before the tag ([ARMARM] chapter B2, the memory model's Load-Acquire and Store-Release, section
;; from memory: *(unverified)*). The code they name was cleaned and invalidated for every core before the release,
;; and an address of the region takes new code only after a drop of every block, which stops the other threads
;; (rec-reset): the entry the probe takes needs no more than the run loop's entry through the same slot.
;;
;; The lookup is one stub for the run (REC-PROBE-STUB-ENSURE, in the stubs' memory no drop resets: host-code-stub),
;; a leaf the exit calls with BLR (the stubs' memory and the region are separate mappings, which a BL's 128 MiB may
;; not reach): the exit's key in X14, X15 the chain record -> X10 the block's entry, counted in the chain
;; record (u32 at 36), or 0. It takes X10 to X14, X16, X17 and X30, as the exit's own code does (X30 is in the
;; block's frame, the pops take it back), and keeps X9 (the cell the run loop fills where it misses) and X15.

(define-rec-probe-stub
  :ctx rec-a64-ctx :key +a64-t2+ :tbl +a64-t4+
  ;; the key the exit compared with its cells, a context in it where the links have one: the stub is made before the first
  ;; block's translation says where that is
  :load-key (rec-mov +a64-t2+ +a64-t5+)
  :ibtc-probe-align (progn (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn +a64-t2+ :n 0 :immr 0 :imms (1- shift)))
                           (rec-a64-bcond (a64-cond :ne)))
  :ibtc-probe-tag (progn (rec-a64 (a64w ubfm-64 :rd +a64-t3+ :rn +a64-t2+ :n 1 :immr shift :imms (+ shift +rec-ibtc-bits+ -1)))
                         (rec-a64 (a64w ubfm-64 :rd +a64-t5+ :rn +a64-t2+ :n 1 :immr (+ shift +rec-ibtc-bits+) :imms 63))
                         (rec-mov-imm +a64-t4+ ibtc)
                         (if (= (host-rec-one-thread) 0)
                             (progn (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t4+ :rn +a64-t4+ :rm +a64-t3+ :shift 0 :imm6 3))
                                    (rec-a64 (a64w ldar-64 :rt +a64-t1+ :rn +a64-t4+)))
                             (rec-a64 (a64w ldr-64-reg :rt +a64-t1+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1)))
                         (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn +a64-t1+ :n 1 :immr 36 :imms 63))
                         (a64-branch-if :eq 64 +a64-ip0+ +a64-t5+ t))
  :ibtc-probe-budget (progn (rec-a64 (a64w ubfm-32 :rd +a64-ip0+ :rn +a64-t1+ :n 0 :immr 0 :imms 6))
                            (rec-a64 (a64-add-word 32 +a64-ip0+ +a64-ip0+ 1 t))
                            (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn +a64-t6+ :imm12 1))
                            (a64-branch-if :ltu 32 +a64-ip0+ +a64-ip1+ t))
  :ibtc-probe-entry (rec-a64 (a64w ubfm-64 :rd +a64-t1+ :rn +a64-t1+ :n 1 :immr 7 :imms 35))
  :shr-key (rec-a64 (a64w ubfm-64 :rd +a64-t3+ :rn +a64-t2+ :n 1 :immr shift :imms 63))
  :mul (rec-a64 (a64w madd-64 :rd +a64-t3+ :rn +a64-t3+ :rm +a64-t4+ :ra +a64-zr+))
  :shr-slot (rec-a64 (a64w ubfm-64 :rd +a64-t3+ :rn +a64-t3+ :n 1 :immr (- 64 bits) :imms 63))
  :add1-key (rec-a64 (a64-add-word 64 +a64-t2+ +a64-t2+ 1))
  :load-tag-acq (progn (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t5+ :rn +a64-t4+ :rm +a64-t3+ :shift 0 :imm6 3))
                       (rec-a64 (a64w ldar-64 :rt +a64-t5+ :rn +a64-t5+)))
  :beq-tag (a64-branch-if :eq 64 +a64-t5+ +a64-t2+)
  :bez-tag (progn (rec-a64 (a64w cbz-64 :rt +a64-t5+ :imm19 0)) *rec-pos*)
  :next-slot (progn (rec-a64 (a64-add-word 32 +a64-t3+ +a64-t3+ 1))
                    (rec-a64 (a64w ubfm-32 :rd +a64-t3+ :rn +a64-t3+ :n 0 :immr 0 :imms (1- bits))))
  :jmp (rec-a64-b loop)
  :load-u8 (rec-a64 (a64w ldrb-reg :rt +a64-t5+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 0))
  :bnz-u8 (progn (rec-a64 (a64w cbnz-32 :rt +a64-t5+ :imm19 0)) *rec-pos*)
  :sub1-u32 (rec-a64 (a64-add-word 32 +a64-t5+ +a64-t5+ 1 t))
  :load-left (rec-a64 (a64w ldr-32-uimm :rt +a64-t4+ :rn +a64-t6+ :imm12 1))
  :bgeu-u32 (a64-branch-if :ltu 32 +a64-t5+ +a64-t4+ t)
  :load-entry (rec-a64 (a64w ldr-32-reg :rt +a64-t1+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1))
  :ibtc-fill-range (progn (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn +a64-t1+ :n 1 :immr 29 :imms 63))
                          (rec-a64 (a64w cbnz-64 :rt +a64-ip0+ :imm19 0))
                          (let ((p *rec-pos*))
                            (declare (type u32 p))
                            (rec-a64 (a64-add-word 64 +a64-ip0+ +a64-t2+ 1 t))
                            p))
  :ibtc-fill-align (progn (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn +a64-ip0+ :n 0 :immr 0 :imms (1- shift)))
                          (rec-a64-bcond (a64-cond :ne)))
  :ibtc-fill-tag (progn (rec-a64 (a64w ubfm-64 :rd +a64-ip1+ :rn +a64-ip0+ :n 1 :immr (+ shift +rec-ibtc-bits+) :imms 63))
                        (rec-a64 (a64w ubfm-64 :rd +a64-t4+ :rn +a64-ip1+ :n 1 :immr 28 :imms 63))
                        (rec-a64 (a64w cbnz-64 :rt +a64-t4+ :imm19 0))
                        *rec-pos*)
  :ibtc-fill-store (progn (rec-a64 (a64w ubfm-64 :rd +a64-t3+ :rn +a64-ip0+ :n 1 :immr shift :imms (+ shift +rec-ibtc-bits+ -1)))
                          (rec-a64 (a64-add-word 32 +a64-t5+ +a64-t5+ 1))
                          (rec-a64 (a64w orr-log-shift-64 :rd +a64-t5+ :rn +a64-t5+ :rm +a64-t1+ :shift 0 :imm6 7))
                          (rec-a64 (a64w orr-log-shift-64 :rd +a64-t5+ :rn +a64-t5+ :rm +a64-ip1+ :shift 0 :imm6 36))
                          (rec-mov-imm +a64-t4+ ibtc)
                          (if (= (host-rec-one-thread) 0)
                              (progn (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t4+ :rn +a64-t4+ :rm +a64-t3+ :shift 0 :imm6 3))
                                     (rec-a64 (a64w stlr-64 :rt +a64-t5+ :rn +a64-t4+)))
                              (rec-a64 (a64w str-64-reg :rt +a64-t5+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1))))
  :add-base (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t1+ :rn +a64-t4+ :rm +a64-t1+ :shift 0 :imm6 0))
  :inc-probed (rec-a64-record-add 36 1 0)
  :zero-ret (rec-mov +a64-t1+ +a64-zr+)
  :ret-insn (rec-a64 (a64w ret :rn +a64-lr+)))

(define-rec-lcode-probe-stub
  :tbl +a64-t4+
  :load-pc-masked (progn (rec-a64-ctx 4 1 +a64-t2+ (rec-pc-off))
                         (rec-mov-imm +a64-t4+ addr-mask)
                         (rec-a64 (a64w and-log-shift-32 :rd +a64-t2+ :rn +a64-t2+ :rm +a64-t4+ :shift 0 :imm6 0)))
  :compute-f (progn (rec-a64 (a64w ldr-32-uimm :rt +a64-t3+ :rn +a64-t6+ :imm12 10))
                    (rec-a64 (a64w ubfm-64 :rd +a64-t3+ :rn +a64-t3+ :n 1 :immr (- 64 fast-bits) :imms (- 63 fast-bits)))
                    (rec-a64 (a64w ubfm-32 :rd +a64-t5+ :rn +a64-t2+ :n 0 :immr word-shift :imms (min 31 (- (+ word-shift fast-bits) 1))))
                    (rec-a64 (a64w orr-log-shift-64 :rd +a64-t3+ :rn +a64-t3+ :rm +a64-t5+ :shift 0 :imm6 0)))
  :check-ftag (progn (rec-a64 (a64w ldr-32-reg :rt +a64-t5+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1))
                     (rec-a64 (a64-add-word 32 +a64-t5+ +a64-t5+ 1 t))
                     (a64-branch-if :eq 32 +a64-t5+ +a64-t2+ t))
  :load-fnames (rec-a64 (a64w ldrh-reg :rt +a64-t2+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1))
  :load-fepoch (rec-a64 (a64w ldr-64-reg :rt +a64-ip0+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1))
  :load-fslot (rec-a64 (a64w ldr-32-reg :rt +a64-t3+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1))
  :check-noprobe (progn (rec-a64 (a64w ldrb-reg :rt +a64-t5+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 0))
                        (rec-a64 (a64w cbnz-32 :rt +a64-t5+ :imm19 0))
                        *rec-pos*)
  :check-len (progn (rec-a64 (a64w ldrb-reg :rt +a64-t5+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 0))
                    (rec-a64 (a64-add-word 32 +a64-t5+ +a64-t5+ 1 t))
                    (rec-a64 (a64w ldr-32-uimm :rt +a64-t4+ :rn +a64-t6+ :imm12 1))
                    (a64-branch-if :ltu 32 +a64-t5+ +a64-t4+ t))
  :split-names (progn (rec-a64 (a64w ubfm-32 :rd +a64-t5+ :rn +a64-t2+ :n 0 :immr 8 :imms 15))
                      (rec-a64 (a64w ubfm-32 :rd +a64-t2+ :rn +a64-t2+ :n 0 :immr 0 :imms 7)))
  :check-stamps-prep (rec-a64 (a64w ldr-64-uimm :rt +a64-t4+ :rn +a64-t6+ :imm12 6))
  :check-stale0 (progn (rec-a64 (a64w ldr-64-reg :rt +a64-ip1+ :rn +a64-t4+ :rm +a64-t2+ :option 3 :s 1))
                       (a64-branch-if :ltu 64 +a64-ip0+ +a64-ip1+))
  :check-stale1 (progn (rec-a64 (a64w ldr-64-reg :rt +a64-ip1+ :rn +a64-t4+ :rm +a64-t5+ :option 3 :s 1))
                       (a64-branch-if :ltu 64 +a64-ip0+ +a64-ip1+))
  :load-entry (rec-a64 (a64w ldr-32-reg :rt +a64-t1+ :rn +a64-t4+ :rm +a64-t3+ :option 3 :s 1))
  :add-base (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t1+ :rn +a64-t4+ :rm +a64-t1+ :shift 0 :imm6 0))
  :inc-probed (rec-a64-record-add 36 1 0)
  :zero-ret (rec-mov +a64-t1+ +a64-zr+)
  :ret-insn (rec-a64 (a64w ret :rn +a64-lr+)))

(define-rec-link-helpers :write-from-at :ibtc)

(define-rec-link-probe
  :ctx rec-a64-ctx :base-mem rec-a64-base-mem :lcode-p t :key +a64-t2+ :ip0 +a64-ip0+
  :or-key (rec-a64 (a64w orr-log-shift-64 :rd +a64-t2+ :rn +a64-t2+ :rm +a64-ip0+ :shift 0 :imm6 0))
  :call-stub (rec-a64 (a64w blr :rn +a64-ip0+))
  :bnz-hit (rec-a64 (a64w cbnz-64 :rt +a64-t1+ :imm19 (ash (wrap 21 (- hit *rec-pos*)) -2))))

;;; ---- seeds and traps: the interpreter's way beside the native one ------------------------------------

(define-rec-scalar-ops
  :ctx rec-a64-ctx :ip0 +a64-ip0+ :ip1 +a64-ip1+
  :and32 (rec-a64 (a64w and-log-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
  :or32 (rec-a64 (a64w orr-log-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
  :seed-zero (progn (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                    (rec-a64-bcond (a64-cond :ne)))
  :seed-nonzero (progn (rec-a64 (a64w and-log-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                       (when (/= expect mask) (rec-mov-imm +a64-ip0+ expect))
                       (a64-branch-if :eq 32 +a64-ip1+ +a64-ip0+ t)))

(defun rec-trap-check (r)
  "the test of the trap conditions' value in register R (its low 32 bits): a branch to the interpreter's way
   where it is not 0 -> where that branch ends (CBNZ W)"
  (declare (type u8 r))
  (rec-a64 (a64w cbnz-32 :rt r :imm19 0))
  *rec-pos*)

(defun rec-cond-skip (r)
  "the test of a predicate condition's value in register R (its low 32 bits): a branch past the
   instruction's body where it is 0 -> where that branch ends (CBZ W, REC-PATCH-REL32 patches it)"
  (declare (type u8 r))
  (rec-a64 (a64w cbz-32 :rt r :imm19 0))
  *rec-pos*)

;;; ---- calls ---------------------------------------------------------------------------------------------

(define-rec-entry-call :a0 +a64-a0+ :target +a64-ip0+ :base-mem rec-a64-base-mem
  :aot (progn (rec-a64 (a64w bl :imm26 0)) (rec-aot-note addr kind))
  :call-reg (rec-a64 (a64w blr :rn +a64-ip0+)))

(defun rec-a64-step-continues ()
  ;; the result is a C bool in w0's low byte: TST W0, #0xFF (ANDS WZR, W0, #0xFF: N 0, immr 0, imms 7)
  (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn +a64-ret0+ :n 0 :immr 0 :imms 7))
  (rec-a64-bcond (a64-cond :eq)))

(define-rec-call-helpers
  :ctx rec-a64-ctx :ip0 +a64-ip0+ :ip1 +a64-ip1+
  :save-args-fn rec-a64-save-args :restore-args-fn rec-a64-restore-args
  :mask-clear-fn rec-a64-mask-clear :chain-pos-fn rec-a64-chain-pos
  :sp-sub-arg (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ +a64-arg-frame-size+ t))
  :sp-add-arg (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ +a64-arg-frame-size+))
  :save-arg-k (rec-a64 (a64w str-64-uimm :rt r :rn +a64-zr+ :imm12 (+ +a64-arg-save-idx+ k)))
  :load-arg-k (rec-a64 (a64w ldr-64-uimm :rt (+ +a64-a1+ k) :rn +a64-zr+ :imm12 (+ +a64-arg-save-idx+ k)))
  :mask-clear-branch (progn (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                            (rec-a64-bcond (a64-cond :eq)))
  :load-chain-r (rec-a64 (a64w ldr-64-uimm :rt r :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
  :load-chain-u32 (rec-a64 (a64w ldr-32-uimm :rt r :rn r :imm12 0))
  :add-chain-imm (rec-a64 (a64-add-word 32 r r i))
  :chain-add-native (when (/= delta 0)
                      (rec-a64 (a64w ldr-64-uimm :rt +a64-t6+ :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
                      (rec-a64-record-add 16 delta 0)))

(define-rec-scalar-calls +a64-a0+ +a64-a1+ +a64-a2+ +a64-ret0+ rec-a64-save-args rec-a64-restore-args rec-a64-step-continues rec-a64-mask-clear
  :fallback-chain t :call-chain t :chain-pos rec-a64-chain-pos)

(define-rec-zero-wait-note
  :inc-count (progn (rec-a64 (a64w ldr-32-uimm :rt +a64-ip0+ :rn scratch :imm12 0))
                    (rec-a64 (a64-add-word 32 +a64-ip0+ +a64-ip0+ 1))
                    (rec-a64 (a64w str-32-uimm :rt +a64-ip0+ :rn scratch :imm12 0)))
  :chain-pos-fn rec-a64-chain-pos :pos-reg +a64-ip1+
  :store-pos (rec-a64 (a64w str-32-uimm :rt +a64-ip1+ :rn scratch :imm12 1)))

;;; ---- scheduled-frame blocks (state X19 + base cycle X20 + 32-byte scratch [sp + 0..31]) ---------------

(defmacro rec-sched-state-reg () '+a64-s0+)

(defun rec-sched-frame-begin (base-off saved)
  "emit exit epilogue (*rec-exit* = 0) and entry prologue for a scheduled-frame block: state in +a64-s0+,
   base 64-bit cycle from [state + BASE-OFF] in +a64-s1+, 32-byte scratch at [sp + 0..31], guest memory (the
   second argument, X1) at [sp + 64]; SAVED a bit for each other callee-saved register the block holds (its
   aliases, REC-ALIASES-SAVED), each at [sp + 80 + 8 k], the frame a multiple of 16 bytes -> entry offset"
  (declare (type u32 base-off saved))
  (let ((frame (+ 80 (* 16 (ash (+ (logcount saved) 1) -1)))))
    (declare (type u32 frame))
    (setq *rec-pos* 0 *rec-exit* 0)
    (let ((k 0))
      (declare (type u32 k))
      (dotimes (r 32)
        (when (logbitp r saved) (rec-a64-base-mem 8 1 r +a64-zr+ (+ 80 (* 8 k))) (setq k (1+ k)))))
    (rec-a64 (a64w ldp-64-off :rt +a64-s0+ :rt2 +a64-s1+ :rn +a64-zr+ :imm7 6))
    (rec-a64 (a64w ldp-64-off :rt +a64-fp+ :rt2 +a64-lr+ :rn +a64-zr+ :imm7 4))
    (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ frame))
    (rec-a64 (a64w ret :rn +a64-lr+))
    (let ((entry *rec-pos*))
      (declare (type u32 entry))
      (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ frame t))
      (rec-a64 (a64w stp-64-off :rt +a64-fp+ :rt2 +a64-lr+ :rn +a64-zr+ :imm7 4))
      (rec-a64 (a64w stp-64-off :rt +a64-s0+ :rt2 +a64-s1+ :rn +a64-zr+ :imm7 6))
      (let ((k 0))
        (declare (type u32 k))
        (dotimes (r 32)
          (when (logbitp r saved) (rec-a64-base-mem 8 0 r +a64-zr+ (+ 80 (* 8 k))) (setq k (1+ k)))))
      (rec-a64-base-mem 8 0 +a64-a1+ +a64-zr+ 64)
      (rec-mov +a64-s0+ +a64-a0+)
      (rec-a64-base-mem 8 1 +a64-s1+ +a64-s0+ base-off)
      entry)))

(defmacro a64-sched-load (sz r base off) `(rec-a64-base-mem ,sz 1 ,r ,base ,off))
(defmacro a64-sched-store (sz r base off) `(rec-a64-base-mem ,sz 0 ,r ,base ,off))
(defmacro a64-sched-add-u32 (r imm)
  (if (and (integerp imm) (< imm 4096))
      `(rec-a64 (a64-add-word 32 ,r ,r ,imm))
      `(progn (rec-mov-imm +a64-ip0+ ,imm)
              (rec-a64 (a64w add-addsub-shift-32 :rd ,r :rn ,r :rm +a64-ip0+ :shift 0 :imm6 0)))))
(defmacro a64-sched-sub-u32 (dst src imm) `(rec-a64 (a64-add-word 32 ,dst ,src ,imm t)))
(defmacro a64-sched-and-u32 (r mask) `(rec-a64-and-mask ,r ,r ,mask))

(defun rec-sched-branch-ret-z ()
  (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn +a64-ret0+ :n 0 :immr 0 :imms 7))
  (rec-a64-bcond (a64-cond :eq)))

(defun rec-a64-add64-imm (dst src imm)
  "Xdst = Xsrc + IMM (u32): elides 0 when DST=SRC, 1-word ADD imm12 when < 4096 or 4096-aligned < 16 MiB, else mov-imm IP0 + ADD"
  (declare (type u8 dst src) (type u32 imm))
  (cond ((= imm 0) (rec-mov dst src))
        ((< imm 4096) (rec-a64 (a64-add-word 64 dst src imm)))
        ((and (= (logand imm 4095) 0) (< (ash imm -12) 4096))
         (rec-a64 (a64w add-addsub-imm-64 :rd dst :rn src :sh 1 :imm12 (ash imm -12))))
        (t (rec-mov-imm +a64-ip0+ imm)
           (rec-a64 (a64w add-addsub-shift-64 :rd dst :rn src :rm +a64-ip0+ :shift 0 :imm6 0))))
  nil)

(defun rec-sched-load-base (k)
  (declare (type u32 k))
  (rec-a64-add64-imm +a64-t1+ +a64-s1+ k))

(define-rec-sched
  :state-reg +a64-s0+ :stack-reg +a64-zr+ :mem-at 64 :acc +a64-t1+ :tmp +a64-t2+ :arg0 +a64-a0+ :arg1 +a64-a1+ :arg2 +a64-a2+
  :imm64 rec-mov-imm :imm32 rec-mov-imm
  :load-mem a64-sched-load :store-mem a64-sched-store
  :add-u32 a64-sched-add-u32 :sub-u32 a64-sched-sub-u32 :and-u32 a64-sched-and-u32
  :cmp-base-gt (progn (rec-a64-base-mem 8 1 +a64-t2+ +a64-s0+ off)
                      (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn +a64-t2+ :rm +a64-t1+ :shift 0 :imm6 0))
                      (rec-a64-bcond (a64-cond :hi)))
  :cmp-u8-ne (progn (rec-a64-base-mem 1 1 +a64-t1+ +a64-s0+ off)
                    (rec-a64-cmp-imm32 +a64-t1+ imm)
                    (rec-a64-bcond (a64-cond :ne)))
  :cmp-u32-eq (progn (rec-a64-base-mem 4 1 +a64-t1+ +a64-s0+ off)
                     (rec-a64-cmp-imm32 +a64-t1+ imm)
                     (rec-a64-bcond (a64-cond :eq)))
  :add-u64 (progn (rec-a64-base-mem 8 1 +a64-t1+ +a64-s0+ off)
                  (rec-a64-add64-imm +a64-t1+ +a64-t1+ imm)
                  (rec-a64-base-mem 8 0 +a64-t1+ +a64-s0+ off))
  :ring32-store (progn (rec-mov-imm +a64-ip0+ ring-off)
                       (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip0+ :rm +a64-t1+ :shift 0 :imm6 2))
                       (a64-access 4 0 +a64-t2+ +a64-s0+ +a64-ip0+ :context))
  :ring32-load (progn (rec-mov-imm +a64-ip0+ ring-off)
                      (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip0+ :rm +a64-t1+ :shift 0 :imm6 2))
                      (a64-access 4 1 +a64-t2+ +a64-s0+ +a64-ip0+ :context))
  :sat-sub-ge (progn (rec-a64-sub-imm32 +a64-t1+ +a64-t1+ imm)
                     (rec-a64 (a64w subs-addsub-imm-32 :rd +a64-zr+ :rn +a64-t1+ :sh 0 :imm12 0))
                     (rec-a64-bcond (a64-cond :ge))))

;;; ---- ahead-of-time host hooks (aot.lisp) --------------------------------------------------------

(defun rec-a64-aot-addr (r sym)
  "register R = the address of symbol SYM: ADRP (noted as kind 4) + ADD"
  (declare (type u8 r) (type u32 sym))
  (rec-a64 (a64w adrp :rd r :immlo 0 :immhi 0))
  (rec-aot-note sym 4)
  (rec-a64 (a64w add-addsub-imm-64 :rd r :rn r :sh 0 :imm12 0))
  nil)

;; A thread-local object of an object file, by the word that the linker makes for it: Initial-Exec's GOT word, its place
;; from TPIDR_EL0 [AAELF64], or Mach-O's pointer to its descriptor {function, key, offset} [MACHO-TLV]. Kind 15 is noted at
;; the ADRP; the LDR after it takes the low 12 bits.
(defun rec-a64-tls-word (r sym)
  "register R = the 64-bit word that the linker makes for the thread-local symbol SYM"
  (declare (type u8 r) (type u32 sym))
  (rec-a64 (a64w adrp :rd r :immlo 0 :immhi 0))
  (rec-aot-note sym 15)
  (rec-a64 (a64w ldr-64-uimm :rt r :rn r :imm12 0))
  nil)

(defun rec-aot-emit-tls-ie (sym)
  (declare (type u32 sym))
  (rec-a64-tls-word +a64-ip0+ sym)
  (rec-a64 (a64w mrs :o0 1 :op1 3 :crn 13 :crm 0 :op2 2 :rt +a64-ip1+))   ; TPIDR_EL0
  (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip0+ :rm +a64-ip1+ :shift 0 :imm6 0))
  (rec-store-gpr 0 +a64-ip0+)
  1)

(defun rec-aot-emit-tls-call (sym)
  "x0 = SYM's descriptor, and a call of its function, which answers in x0 and changes x16, x17 and the link beside it"
  (declare (type u32 sym))
  (rec-a64-tls-word +a64-ret0+ sym)
  (rec-a64 (a64w ldr-64-uimm :rt +a64-ip0+ :rn +a64-ret0+ :imm12 0))
  (rec-a64 (a64w blr :rn +a64-ip0+))
  1)

;; rec-aot-patch-branch is derived above by DEFINE-REC-RELOC-PATCHER from DEFABI-RELOCS + DEFINSN.

(define-rec-aot-branch-ops
  :jump (rec-a64 (a64w b-uncond :imm26 0))
  :cmp-npc-jne (progn (rec-mov-imm +a64-ip0+ pc) (a64-branch-if :eq 64 +a64-ip1+ +a64-ip0+ t))
  :branch-z-skip (progn (rec-a64 (if (= nz 1) (a64w cbnz-64 :rt reg :imm19 0) (a64w cbz-64 :rt reg :imm19 0))) *rec-pos*)
  :branch-z (progn (rec-a64 (if (= nz 1) (a64w cbnz-64 :rt reg :imm19 0) (a64w cbz-64 :rt reg :imm19 0))) (rec-aot-note target kind))
  :extend-ret (case kind
                (0 (rec-a64 (a64w sbfm-64 :rd +a64-ret0+ :rn +a64-ret0+ :n 1 :immr 0 :imms 7)))
                (1 (rec-a64 (a64w ubfm-32 :rd +a64-ret0+ :rn +a64-ret0+ :n 0 :immr 0 :imms 7)))
                (2 (rec-a64 (a64w sbfm-64 :rd +a64-ret0+ :rn +a64-ret0+ :n 1 :immr 0 :imms 15)))
                (3 (rec-a64 (a64w ubfm-32 :rd +a64-ret0+ :rn +a64-ret0+ :n 0 :immr 0 :imms 15)))
                (4 (rec-a64 (a64w sbfm-64 :rd +a64-ret0+ :rn +a64-ret0+ :n 1 :immr 0 :imms 31)))
                (5 (rec-a64 (a64w orr-log-shift-32 :rd +a64-ret0+ :rn +a64-zr+ :rm +a64-ret0+ :shift 0 :imm6 0)))))

(defun rec-aot-switch-p () t)

(defun rec-aot-switch-entry (v)
  "a table's entry, V for now (tools/cbcaot/switch.lisp)"
  (declare (type u32 v))
  (rec-a64 v)
  nil)

(defun rec-aot-emit-switch (x wide low n out)
  "a jump by the table that is written right after it: N entries of 32 bits, each a place from the table's start, the first
   for LOW, by host register X (all 64 bits of it where WIDE is 1, else 32); any other value goes to the block at OUT, 0
   where there is none"
  (declare (type u8 x wide) (type u64 low out) (type u32 n))
  (cond ((= low 0) (rec-mov +a64-ip0+ x))
        ((= wide 1)
         (rec-mov-imm +a64-ip1+ low)
         (rec-a64 (a64w sub-addsub-shift-64 :rd +a64-ip0+ :rn x :rm +a64-ip1+ :shift 0 :imm6 0)))
        (t
         (rec-mov-imm +a64-ip1+ low)
         (rec-a64 (a64w sub-addsub-shift-32 :rd +a64-ip0+ :rn x :rm +a64-ip1+ :shift 0 :imm6 0))))
  (when (/= out 0)
    (if (= wide 1)
        (rec-a64 (a64w subs-addsub-imm-64 :rd +a64-zr+ :rn +a64-ip0+ :sh 0 :imm12 (1- n)))
        (rec-a64 (a64w subs-addsub-imm-32 :rd +a64-zr+ :rn +a64-ip0+ :sh 0 :imm12 (1- n))))
    (rec-a64 (a64w b-cond :cond (a64-cond :hi) :imm19 0))   ; HI
    (rec-aot-note out 5))
  (rec-a64 (a64w adr :rd +a64-ip1+ :immhi 4 :immlo 0))      ; the table, past this and the next three
  (rec-a64 (a64w ldrsw-reg :rt +a64-ip0+ :rn +a64-ip1+ :rm +a64-ip0+ :option 2 :s 1))   ; UXTW 2
  (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
  (rec-a64 (a64w br :rn +a64-ip0+))
  nil)

(defun rec-aot-jump-len () 4)

(defun rec-aot-veneer-word () (a64w b-uncond :imm26 0))

(define-rec-fixed-frame-aot +a64-ip1+ :custom-stack-args t :custom-host-pointer t :custom-direct-entry t)

;; a call through a pointer that may be the host's: an address outside the image's words. The indirect target is in
;; X17; the host's way reads it back from the context, past the argument registers' loads
(declaim (type u16 *a64-callr-ra*))
(defparameter *a64-callr-ra* 0 "the guest GPR that holds the pointer of the host call being written")

(defun rec-aot-callr-outside (ra base ncode)
  (declare (type u16 ra) (type u64 base ncode))
  (setq *a64-callr-ra* ra)
  (let ((high 0) (low 0) (zero 0) (over 0) (in 0))
    (declare (type u32 high low zero over in))
    (rec-mov-imm +a64-ip0+ (wrap 64 (+ base (* 8 ncode))))
    (setq high (a64-branch-if :ltu 64 +a64-ip1+ +a64-ip0+ t))
    (rec-mov-imm +a64-ip0+ base)
    (setq low (a64-branch-if :ltu 64 +a64-ip1+ +a64-ip0+ t))
    (setq zero (rec-aot-emit-branch-z-skip +a64-ip1+ 0))
    (rec-a64 (a64w b-uncond :imm26 0))
    (setq over *rec-pos*)
    (rec-patch-rel32 low)
    (rec-patch-rel32 zero)
    (rec-a64 (a64w b-uncond :imm26 0))
    (setq in *rec-pos*)
    (rec-patch-rel32 high)
    (rec-patch-rel32 over)
    (rec-store-gpr ra +a64-ip1+)
    in))

(defun rec-aot-hcall-indirect-call ()
  (rec-load-gpr +a64-ip0+ *a64-callr-ra*)
  (rec-a64 (a64w blr :rn +a64-ip0+))
  nil)

;; a host call's words past X0..X7: 8 bytes each from [SP] up, SP kept 16-byte aligned. AOT-EMIT-HOST-STACK-ARGS asks
;; for COUNT, then pushes the last argument first. The guest passes eight in registers on this host, so argument G of
;; them is at [state.r[9] + 8*(G-8)]
(declaim (type u32 *a64-stack-slot*))
(defparameter *a64-stack-slot* 0 "the slot above the next word to push")

(defun rec-a64-stack-bytes (count)
  (declare (type u32 count))
  (wrap 32 (* 16 (ceiling count 2))))

(defun rec-aot-stack-arg-pad (count)
  (declare (type u32 count))
  (setq *a64-stack-slot* count)
  (when (> count 0)
    (rec-a64 (a64w sub-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 0 :imm12 (rec-a64-stack-bytes count))))
  nil)

(defun rec-aot-stack-arg-push (g indirect deref-bytes wide)
  (declare (type u16 g deref-bytes) (type u8 indirect wide) (ignore indirect deref-bytes wide))
  (setq *a64-stack-slot* (- *a64-stack-slot* 1))
  (if (< g 8)
      (rec-load-gpr +a64-ip0+ g)
      (progn (rec-load-gpr +a64-ip1+ 9)
             (rec-a64-base-mem 8 1 +a64-ip0+ +a64-ip1+ (* 8 (- g 8)))))
  (rec-a64-base-mem 8 0 +a64-ip0+ +a64-zr+ (* 8 *a64-stack-slot*))
  nil)

(defun rec-aot-drop-args (count)
  (declare (type u32 count))
  (when (> count 0)
    (rec-a64 (a64w add-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 0 :imm12 (rec-a64-stack-bytes count))))
  nil)

(define-rec-aot-dense-indirect
  :ctx rec-a64-ctx :ip1 +a64-ip1+ :a0 +a64-a0+
  :range-check (progn
                 (rec-mov-imm +a64-ip0+ base)
                 (rec-a64 (a64w sub-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                 (rec-mov-imm +a64-t0+ (* 8 ncode))
                 (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn +a64-ip0+ :rm +a64-t0+ :shift 0 :imm6 0))
                 (rec-a64-bcond (a64-cond :hs)))
  :load-entry-zero (progn
                     (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn +a64-ip0+ :n 1 :immr 3 :imms 63))
                     (rec-a64-aot-addr +a64-t0+ table-sym)
                     (rec-a64 (a64w ldr-32-reg :rt +a64-t0+ :rn +a64-t0+ :rm +a64-ip0+ :option 3 :s 1))
                     (rec-a64 (a64w cbz-32 :rt +a64-t0+ :imm19 0))
                     *rec-pos*)
  :compute-target-inline (progn
                           (rec-a64-aot-addr +a64-t1+ text-sym)
                           (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t1+ :rn +a64-t1+ :rm +a64-t0+ :shift 0 :imm6 0))
                           (rec-a64 (a64w sub-addsub-imm-64 :rd +a64-t1+ :rn +a64-t1+ :sh 0 :imm12 1)))
  :compute-target-stub (progn
                         (rec-a64-aot-addr +a64-t1+ text-sym)
                         (rec-a64 (a64w add-addsub-shift-64 :rd +a64-t1+ :rn +a64-t1+ :rm +a64-t0+ :shift 0 :imm6 0))
                         (if (> save-k 0)
                             (rec-a64 (a64w add-addsub-imm-64 :rd +a64-t1+ :rn +a64-t1+ :sh 0 :imm12 (1- save-k)))
                             (rec-a64 (a64w sub-addsub-imm-64 :rd +a64-t1+ :rn +a64-t1+ :sh 0 :imm12 1))))
  :jump-target (rec-a64 (a64w br :rn +a64-t1+)))

(defmacro a64-atomic-ll-dispatch (wc-var rt rn)
  "emit the LL instruction for WC (0=8, 1=16, 2=32, 3=64) derived from core:atomic-strategy on isa.a64::a64"
  `(case ,wc-var
     ,@(loop for (wc bits) in '((0 8) (1 16) (2 32) (t 64))
             for ll = (choose-atomic-insn 'isa.a64::a64 :op :ll :width bits :order :acquire)
             do (unless ll (error "emita64: no acquire LL instruction for width ~D" bits))
             collect `(,wc (rec-a64 (a64w ,(insn-name ll) :rt ,rt :rn ,rn))))))

(defmacro a64-atomic-sc-dispatch (wc-var rs rt rn)
  "emit the SC instruction for WC (0=8, 1=16, 2=32, 3=64) derived from core:atomic-strategy on isa.a64::a64"
  `(case ,wc-var
     ,@(loop for (wc bits) in '((0 8) (1 16) (2 32) (t 64))
             for sc = (choose-atomic-insn 'isa.a64::a64 :op :sc :width bits :order :release)
             do (unless sc (error "emita64: no release SC instruction for width ~D" bits))
             collect `(,wc (rec-a64 (a64w ,(insn-name sc) :rs ,rs :rt ,rt :rn ,rn))))))

(defun rec-a64-aot-ldaxr (wc rt rn)
  (declare (type u8 wc rt rn))
  (a64-atomic-ll-dispatch wc rt rn)
  nil)

(defun rec-a64-aot-stlxr (wc rs rt rn)
  (declare (type u8 wc rs rt rn))
  (a64-atomic-sc-dispatch wc rs rt rn)
  nil)

(defun rec-a64-aot-again (st loop)
  (declare (type u8 st) (type u32 loop))
  (rec-a64 (a64w cbnz-32 :rt st :imm19 (ash (wrap 21 (- loop *rec-pos*)) -2)))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-lse-insns-present-p ()
    "true when the loaded isa.a64::a64 model defines FEAT_LSE direct RMW/CAS instructions across all widths"
    (and (every (lambda (kw)
                  (every (lambda (bits)
                           (let ((st (atomic-strategy 'isa.a64::a64 :op kw :width bits
                                                      :order :seq-cst :features '(:lse))))
                             (and (member (getf st :kind) '(:direct :direct-clr))
                                  (getf st :insn))))
                         '(8 16 32 64)))
                '(:cas :add :and :or :xor :swap))
         t))
  (defparameter *rec-a64-feature-bits* (if (a64-lse-insns-present-p) '(:lse) '())
    "optional A64 host CPU feature keywords beyond ARMv8.0 baseline that the loaded model has forms for, bit-indexed for *rec-host-features*")
  (defun rec-a64-feature-bit (kw) (position kw *rec-a64-feature-bits*)))

(defconstant +rec-a64-feat-lse+ 1)

;; Baseline A64 host code targets ARMv8.0 (Cortex-A53/A57/A72/A73 have no LSE; tools/xcc/README.md).
;; Host target options (--march=armv8.1-a, --features=lse) set bits in *rec-host-features*; the
;; emulated machine's guest A64 model (XSPE_A64_MODEL) never enables host LSE on its own.
(setq *rec-host-features* 0)

(defmacro a64-emit-atomic-body (op-var wc-var rd-var val-var tmp-var st-var)
  "expand sequentially-consistent atomic body from core:atomic-strategy on isa.a64::a64:
   when the loaded A64 model defines FEAT_LSE encodings, selects single-instruction RCsc atomics
   (CASAL/LDADDAL/LDCLRAL/LDSETAL/LDEORAL/SWPAL) if the host target enables +rec-a64-feat-lse+
   in *rec-host-features*; otherwise emits the derived ARMv8.0 LDAXR/STLXR loop + DMB ISH."
  (let ((llsc-body
          ;; ARMv8.0 LL/SC loop + trailing DMB ISH (derived from :ll/:sc strategies)
          `(progn
             (let ((loop 0))
               (declare (type u32 loop))
               (cond ((= ,op-var #x24)
                      (rec-load-gpr ,tmp-var ,rd-var)
                      (case ,wc-var
                        (0 (rec-a64 (a64w ubfm-32 :rd ,tmp-var :rn ,tmp-var :n 0 :immr 0 :imms 7)))
                        (1 (rec-a64 (a64w ubfm-32 :rd ,tmp-var :rn ,tmp-var :n 0 :immr 0 :imms 15)))
                        (2 (rec-a64 (a64w orr-log-shift-32 :rd ,tmp-var :rn +a64-zr+ :rm ,tmp-var :shift 0 :imm6 0))))
                      (setq loop *rec-pos*)
                      (rec-a64-aot-ldaxr ,wc-var +a64-ip1+ +a64-ip0+)
                      (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn +a64-ip1+ :rm ,tmp-var :shift 0 :imm6 0))
                      (let ((differ (rec-a64-bcond (a64-cond :ne))) (done 0))
                        (declare (type u32 differ done))
                        (rec-a64-aot-stlxr ,wc-var ,st-var ,val-var +a64-ip0+)
                        (rec-a64-aot-again ,st-var loop)
                        (rec-a64 (a64w b-uncond :imm26 0))
                        (setq done *rec-pos*)
                        (rec-patch-rel32 differ)
                        (rec-a64 (a64w clrex :crm 15))
                        (rec-patch-rel32 done)))
                     ((= ,op-var #x29)
                      (setq loop *rec-pos*)
                      (rec-a64-aot-ldaxr ,wc-var +a64-ip1+ +a64-ip0+)
                      (rec-a64-aot-stlxr ,wc-var ,st-var ,val-var +a64-ip0+)
                      (rec-a64-aot-again ,st-var loop))
                     (t
                      (setq loop *rec-pos*)
                      (rec-a64-aot-ldaxr ,wc-var +a64-ip1+ +a64-ip0+)
                      (rec-a64 (case ,op-var
                                 (#x25 (a64w add-addsub-shift-64 :rd ,tmp-var :rn +a64-ip1+ :rm ,val-var :shift 0 :imm6 0))
                                 (#x26 (a64w and-log-shift-64 :rd ,tmp-var :rn +a64-ip1+ :rm ,val-var :shift 0 :imm6 0))
                                 (#x27 (a64w orr-log-shift-64 :rd ,tmp-var :rn +a64-ip1+ :rm ,val-var :shift 0 :imm6 0))
                                 (t (a64w eor-log-shift-64 :rd ,tmp-var :rn +a64-ip1+ :rm ,val-var :shift 0 :imm6 0))))
                      (rec-a64-aot-stlxr ,wc-var ,st-var ,tmp-var +a64-ip0+)
                      (rec-a64-aot-again ,st-var loop))))
             ;; the STLXR keeps what is before it, but no LDR behind it: a seq_cst load is one, its own barrier after it
             (rec-a64 (a64w dmb :crm 11)))))
    (if (not (a64-lse-insns-present-p))
        llsc-body
        (labels ((one-lse-width (kw bits)
                   (let* ((st (atomic-strategy 'isa.a64::a64 :op kw :width bits :order :seq-cst :features '(:lse)))
                          (kind (getf st :kind))
                          (insn (getf st :insn))
                          (f (getf st :fields)))
                     (unless insn (error "emita64: no direct LSE atomic for ~S width ~D" kw bits))
                     (cond ((eq kw :cas)
                            `(progn
                               (rec-load-gpr +a64-ip1+ ,rd-var)
                               (rec-a64 (a64w ,(insn-name insn) :rs +a64-ip1+ :rt ,val-var :rn +a64-ip0+ ,@f))))
                           ((eq kind :direct-clr)
                            `(progn
                               (rec-a64 (a64w orn-log-shift-64 :rd ,tmp-var :rn +a64-zr+ :rm ,val-var :shift 0 :imm6 0))
                               (rec-a64 (a64w ,(insn-name insn) :rs ,tmp-var :rt +a64-ip1+ :rn +a64-ip0+ ,@f))))
                           (t
                            `(rec-a64 (a64w ,(insn-name insn) :rs ,val-var :rt +a64-ip1+ :rn +a64-ip0+ ,@f)))))))
          `(if (/= (logand *rec-host-features* +rec-a64-feat-lse+) 0)
               ;; FEAT_LSE RCsc atomics derived from DEFINSN :atomic facts. No trailing DMB ISH is needed:
               ;; in Arm's formal model [range([Exp & R & A]; amo; [Exp & W & L])]; po; [Exp & M] is in
               ;; Barrier-ordered-before, so a later plain seq_cst LDR (with its own trailing barrier)
               ;; cannot pass the atomic's store; a failed CASAL still carries acquire, and Rt is never XZR.
               (case ,op-var
                 ,@(loop for (code kw) in '((#x24 :cas) (#x25 :add) (#x26 :and) (#x27 :or) (#x28 :xor) (t :swap))
                         collect `(,code
                                   (case ,wc-var
                                     (0 ,(one-lse-width kw 8))
                                     (1 ,(one-lse-width kw 16))
                                     (2 ,(one-lse-width kw 32))
                                     (t ,(one-lse-width kw 64))))))
               ,llsc-body)))))

;; A64 keeps none of the four ([ARMARM] B2.3); DMB's options for the inner shareable domain. LD and ST cost a little
;; less than the whole, two of them more
(define-rec-order :keeps ()
  :barriers (((:ll :ls) 2 (rec-a64 (a64w dmb :crm 9)))
             ((:ss) 2 (rec-a64 (a64w dmb :crm 10)))
             ((:ll :ls :ss :sl) 3 (rec-a64 (a64w dmb :crm 11)))))

(defun rec-aot-emit-atomic (op wc rd ra rb)
  "emit A64 sequentially-consistent atomic derived from core:atomic-strategy or DMB ISH fence with state flushed"
  (declare (type u8 op wc rd ra rb))
  (if (= op #x2A)
      (when (/= wc 3) (rec-a64 (a64w dmb :crm 11)))   ; every kind but the compiler's own
      (let ((val (rec-temp)) (tmp (rec-temp)) (st (rec-temp)))
        (declare (type u8 val tmp st))
        (rec-load-gpr +a64-ip0+ ra)
        (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn (rec-reg :membase) :rm +a64-ip0+ :shift 0 :imm6 0))
        (rec-load-gpr val rb)
        (a64-emit-atomic-body op wc rd val tmp st)
        (rec-store-gpr rd +a64-ip1+)
        (rec-temp-free st +no-reg+)
        (rec-temp-free tmp +no-reg+)
        (rec-temp-free val +no-reg+)))
  nil)

(define-rec-aot-hcall-fp :a64
  :fp-load-form (rec-a64-fctx (if (= double 1) 64 32) 1 hw (rec-gpr-off g))
  :fp-store-double-form (rec-a64-fctx 64 0 :rf (rec-gpr-off g))
  :fp-ret-single-form (progn (rec-a64 (a64w fmov-float-gen-s2w :ftype 0 :rd :ri :rn :rf))
                             (rec-store-gpr g :ri)))

;;; The entry for the host of an object's function (aot.lisp, aot-direct-thunk-try), and its fresh one. From sp up: the
;;; frame record, the context and memory registers, the state the entry makes, what it keeps past it and the bitcode's
;;; stack. Below sp, the one frame that all the blocks run in (rec-emit-frame-in). A call of the bitcode is BL: the
;;; function's first block puts x30 into r254, as the bitcode has it, and its return takes it from there.

(defconstant +a64-entry-save+ 32 "the bytes below an entry's state")

(defun rec-aot-emit-pcrel-addr (reg addr)
  "host GPR REG = the address of the object's ADDR, by the page and its low 12 bits (kind 14 at the ADRP)"
  (declare (type u8 reg) (type u64 addr))
  (rec-a64 (a64w adrp :rd reg :immlo 0 :immhi 0))
  (rec-aot-note addr 14)
  (rec-a64 (a64w add-addsub-imm-64 :rd reg :rn reg :sh 0 :imm12 0))
  nil)

(defun rec-a64-entry-bytes (total-bytes)
  (declare (type u32 total-bytes))
  (logand (+ total-bytes +a64-entry-save+ 15) #xFFFFFFF0))

(defun rec-a64-entry-sp (down total-bytes)
  "sp by the bytes of an entry, down (DOWN 1) or up"
  (declare (type u8 down) (type u32 total-bytes))
  (let* ((n (rec-a64-entry-bytes total-bytes)) (high (ash n -12)) (low (logand n 4095)))
    (declare (type u32 n high low))
    (when (> high 4095)
      (host-write-string "cbcaot: an entry's frame of ") (host-write-udec n)
      (host-write-string " bytes is past the 16 MiB that sp moves by here") (host-newline)
      (host-exit-status 2))
    (when (> high 0)
      (rec-a64 (if (= down 1)
                   (a64w sub-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 1 :imm12 high)
                   (a64w add-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 1 :imm12 high))))
    (when (> low 0)
      (rec-a64 (if (= down 1)
                   (a64w sub-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 0 :imm12 low)
                   (a64w add-addsub-imm-64 :rd +a64-zr+ :rn +a64-zr+ :sh 0 :imm12 low)))))
  nil)

(defun rec-aot-direct-enter (total-bytes sp-off)
  (declare (type u32 total-bytes sp-off))
  (rec-a64-entry-sp 1 total-bytes)
  (rec-a64 (a64w stp-64-off :rt 29 :rt2 30 :rn +a64-zr+ :imm7 0))
  (rec-a64 (a64w stp-64-off :rt (rec-reg :context) :rt2 (rec-reg :membase) :rn +a64-zr+ :imm7 2))
  (rec-a64 (a64w add-addsub-imm-64 :rd 29 :rn +a64-zr+ :sh 0 :imm12 0))
  (rec-a64 (a64w add-addsub-imm-64 :rd (rec-reg :context) :rn +a64-zr+ :sh 0 :imm12 +a64-entry-save+))
  (rec-aot-direct-lea-ctx 255 sp-off)
  ;; no exception, no stack of the host's kept, no limit (struct cbc: exc, sp_host, sp_limit)
  (rec-a64-ctx 8 0 +a64-zr+ #x810)
  (rec-a64-ctx 8 0 +a64-zr+ #x828)
  (rec-a64-ctx 8 0 +a64-zr+ #x830)
  nil)

(defun rec-aot-direct-leave (total-bytes)
  (declare (type u32 total-bytes))
  (rec-a64 (a64w ldp-64-off :rt (rec-reg :context) :rt2 (rec-reg :membase) :rn +a64-zr+ :imm7 2))
  (rec-a64 (a64w ldp-64-off :rt 29 :rt2 30 :rn +a64-zr+ :imm7 0))
  (rec-a64-entry-sp 0 total-bytes)
  (rec-a64 (a64w ret :rn 30))
  nil)

(defun rec-aot-fresh-enter (bytes slot)
  "a fresh entry's start (aot-fresh-entry): r255 kept, and then the top of BYTES (a multiple of 16) above what is kept"
  (declare (type u32 bytes slot) (ignore slot))
  (rec-a64-entry-sp 1 bytes)
  (rec-a64 (a64w stp-64-off :rt 29 :rt2 30 :rn +a64-zr+ :imm7 0))
  (rec-a64-ctx 8 1 +a64-ip0+ (rec-gpr-off 255))
  (rec-a64 (a64w str-64-uimm :rt +a64-ip0+ :rn +a64-zr+ :imm12 2))
  (rec-a64 (a64w add-addsub-imm-64 :rd 29 :rn +a64-zr+ :sh 0 :imm12 0))
  (rec-a64-add64-imm +a64-ip0+ 29 (+ bytes +a64-entry-save+))
  (rec-store-gpr 255 +a64-ip0+)
  nil)

(defun rec-aot-fresh-call (target kind)
  "the fresh entry's call of TARGET, in a frame of the blocks' own below it: what they keep in registers is the caller's"
  (declare (type u64 target) (type u8 kind))
  (rec-a64 (a64w stp-64-pre :rt +a64-fp+ :rt2 +a64-lr+ :rn +a64-zr+ :imm7 (wrap 7 (- +a64-frame-slots+))))
  (rec-a64 (a64w bl :imm26 0))
  (rec-aot-note target kind)
  (rec-a64 (a64w ldp-64-post :rt +a64-fp+ :rt2 +a64-lr+ :rn +a64-zr+ :imm7 +a64-frame-slots+))
  nil)

(defun rec-aot-fresh-leave (bytes)
  (declare (type u32 bytes))
  (rec-a64 (a64w ldr-64-uimm :rt +a64-ip0+ :rn +a64-zr+ :imm12 2))
  (rec-store-gpr 255 +a64-ip0+)
  (rec-a64 (a64w ldp-64-off :rt 29 :rt2 30 :rn +a64-zr+ :imm7 0))
  (rec-a64-entry-sp 0 bytes)
  (rec-a64 (a64w ret :rn 30))
  nil)

(defun rec-a64-entry-arg (slot-idx total-bytes)
  "where the stack argument SLOT-IDX of an entry's caller is, from the state"
  (declare (type u32 slot-idx total-bytes))
  (+ (- (rec-a64-entry-bytes total-bytes) +a64-entry-save+) (* 8 slot-idx)))

(define-rec-aot-direct-helpers :a64
  :lea-ctx-reg +a64-ip1+
  :lea-ctx-form (rec-a64-add64-imm +a64-ip1+ (rec-reg :context) off)
  :ctx-load64 (rec-a64-ctx 8 1 :reg :off)
  :ctx-store64 (rec-a64-ctx 8 0 :reg :off)
  :stack-tmp +a64-ip0+
  :stack-off-fn rec-a64-entry-arg
  :ret-load (progn (rec-a64-ctx (min 8 bytes) 1 +a64-ret0+ off)
                   (when (= bytes 16) (rec-a64-ctx 8 1 +a64-a1+ (+ off 8))))
  :fp-double-store (rec-a64-fctx 64 0 hw off)
  :fp-single-store (progn (rec-a64 (a64w fmov-float-gen-s2w :ftype 0 :rd +a64-ip0+ :rn hw))
                          (rec-a64-ctx 8 0 +a64-ip0+ off))
  :va-gpr-load (progn (rec-load-gpr dst (abi-number core::xcc :stack-args))
                      (rec-a64-base-mem 8 1 dst dst (* 8 (- g 8))))
  :va-fp-load (progn (rec-load-gpr +a64-ip0+ (abi-number core::xcc :stack-args))
                     (rec-a64-base-mem 8 1 +a64-ip0+ +a64-ip0+ (* 8 (- g 8)))
                     (if (= double 1)
                         (rec-a64 (a64w fmov-float-gen-x2d :ftype 1 :rd v :rn +a64-ip0+))
                         (rec-a64 (a64w fmov-float-gen-w2s :ftype 0 :rd v :rn +a64-ip0+)))))

(defun rec-aot-direct-local-call (stub target-off)
  (declare (type u32 stub target-off))
  (let* ((at (+ stub *rec-pos*)) (far (if (> target-off at) (- target-off at) (- at target-off))))
    (declare (type u32 at far))
    (when (>= far #x8000000)
      (host-write-string "cbcaot: an entry at .text+") (host-write-hex at 8) (host-write-string " is ") (host-write-udec far)
      (host-write-string " bytes from its function, past a branch's 128 MiB") (host-newline)
      (host-exit-status 2))
    (rec-a64 (a64w bl :imm26 (ldb (byte 26 2) (wrap 32 (- target-off at))))))
  nil)

(defun rec-aot-direct-trampoline-call (stub blk-off tramp-off)
  (declare (type u32 stub blk-off tramp-off) (ignore tramp-off))
  (rec-emit-frame-in)
  (rec-aot-direct-local-call stub blk-off)
  (rec-emit-pops)
  nil)

(defun rec-aot-emit-link-store ()
  "at a function's start: the host's return address, r254"
  (rec-store-gpr 254 +a64-lr+)
  nil)

(defun rec-aot-emit-link-load ()
  (rec-a64-gpr-to +a64-lr+ 254)
  nil)

(defun rec-aot-emit-link-return ()
  (rec-a64 (a64w ret :rn +a64-lr+))
  nil)

(defun rec-aot-callr-pointer (ra)
  "the function pointer in guest GPR RA to where the host call's own form takes it from (REC-AOT-HCALL-INDIRECT-CALL)"
  (declare (type u16 ra))
  (setq *a64-callr-ra* ra)
  (rec-aot-load-ind-target ra)
  (rec-store-gpr ra +a64-ip1+)
  nil)

(defun rec-aot-emit-stop ()
  (rec-a64 (a64w brk :imm16 #xCBC))
  1)

(defun rec-a64-gpr-to (dst g)
  "guest GPR G, from its alias or the state, to DST"
  (declare (type u8 dst) (type u16 g))
  (let ((a (aref *rec-alias* g)))
    (declare (type u8 a))
    (if (/= a +no-reg+)
        (rec-mov dst a)
        (rec-load-gpr dst g)))
  nil)

;; the divide has no plan here (src/isa/cbc/int.lisp): all of it is this, and its own instruction raises for nothing. x30 is
;; free within a function of an object, whose entry stored it (REC-AOT-EMIT-LINK-STORE)
(defun rec-aot-emit-divide-edge (insn)
  (declare (type u64 insn))
  (let* ((op (ldb (byte 8 56) insn)) (top (- (ash 8 (ldb (byte 2 52) insn)) 1)) (rd (ldb (byte 8 32) insn))
         (signed (logand op 1)) (a (aref *rec-alias* rd)))
    (declare (type u8 op top rd signed a))
    (flet ((operand (dst g)
             (declare (type u8 dst g))
             (rec-a64-gpr-to dst g)
             (cond ((= top 63) nil)
                   ((= signed 1) (rec-a64 (a64w sbfm-64 :rd dst :rn dst :n 1 :immr 0 :imms top)))
                   (t (rec-a64 (a64w ubfm-64 :rd dst :rn dst :n 1 :immr 0 :imms top))))
             nil))
      (operand +a64-ip0+ (ldb (byte 8 16) insn))
      (operand +a64-ip1+ (ldb (byte 8 0) insn)))
    (rec-a64 (a64w cbnz-64 :rt +a64-ip1+ :imm19 0))
    (let ((over *rec-pos*))
      (declare (type u32 over))
      (rec-aot-emit-stop)
      (rec-patch-rel32 over))
    (if (= signed 1)
        (rec-a64 (a64w sdiv-64 :rd +a64-lr+ :rn +a64-ip0+ :rm +a64-ip1+))
        (rec-a64 (a64w udiv-64 :rd +a64-lr+ :rn +a64-ip0+ :rm +a64-ip1+)))
    (if (>= op 6)
        (rec-a64 (a64w msub-64 :rd +a64-ip0+ :rn +a64-lr+ :rm +a64-ip1+ :ra +a64-ip0+))
        (rec-mov +a64-ip0+ +a64-lr+))
    (when (< top 63)
      (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn +a64-ip0+ :n 1 :immr 0 :imms top)))
    (rec-store-gpr rd +a64-ip0+)
    (when (/= a +no-reg+)
      (rec-mov a +a64-ip0+)))
  1)

(define-rec-aot-thunk :a64
  :prologue (rec-a64 (a64w stp-64-pre :rt :tf-fp :rt2 :tf-link :rn +a64-zr+ :imm7 (wrap 7 :tf-neg-fwords)))
  :save-int-pair (rec-a64 (a64w stp-64-off :rt :tf-r1 :rt2 :tf-r2 :rn +a64-zr+ :imm7 :tf-off8))
  :save-int (rec-a64 (a64w str-64-uimm :rt :tf-r :rn +a64-zr+ :imm12 :tf-off8))
  :save-float-pair (rec-a64 (a64w stp-fpsimd-simdfp-offset :opc 1 :rt :tf-r1 :rt2 :tf-r2 :rn +a64-zr+ :imm7 :tf-off8))
  :save-float (rec-a64 (a64w str-v-bhsd-uimm :size 3 :rt :tf-r :rn +a64-zr+ :imm12 :tf-off8))
  :load-desc (rec-a64-aot-addr :tf-a0 0)
  :load-args (rec-a64 (a64w add-addsub-imm-64 :rd :tf-a1 :rn +a64-zr+ :sh 0 :imm12 :tf-sbase))
  :call (progn (rec-a64 (a64w bl :imm26 0)) (rec-aot-note 0 0))
  :return-float (rec-a64 (a64w fmov-float-gen-x2d :ftype 1 :rd :tf-rf :rn :tf-ri))
  :epilogue (progn (rec-a64 (a64w ldp-64-post :rt :tf-fp :rt2 :tf-link :rn +a64-zr+ :imm7 :tf-fwords))
                   (rec-a64 (a64w ret :rn :tf-link))))

;;; ---- a guest's declared space: space.lisp's hooks, the host's forms of DEFINE-REC-SPACE's expansion -------
;;;
;;; The access is a load or store at [context + the space + addr], the space's offset in IP0 (the wide space's
;;; [membase + addr]). A store's write hook is the AAPCS64 call (context callee-saved, X0 the state, W1 the
;;; address, W2 the bytes), queued to a cold stub after the block's exit when the space has a write filter.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-space-access-forms (state slot)
    "the access to the space of STATE held at SLOT"
    `(defun rec-a64-space (load width r addr)
       "load (LOAD 1) or store WIDTH bits (8, 16, 32, 64, 128) of register R at [context + space + ADDR]"
       (declare (type u8 load width r addr))
       (let ((off (slot-offset ,state ,slot)))
         (declare (type u32 off))
         (rec-a64-add64-imm +a64-ip0+ (rec-reg :context) off)
         (if (= width 128)
             (rec-a64 (if (= load 1)
                          (a64w ldr-v-q-reg :size 0 :rt r :rn +a64-ip0+ :rm addr :option 3 :s 0)
                          (a64w str-v-q-reg :size 0 :rt r :rn +a64-ip0+ :rm addr :option 3 :s 0)))
             (a64-access (ash width -3) load r +a64-ip0+ addr :context)))
       nil))

  (defun rec-space-wide-access-forms (bits &optional fastmem mask-bits)
    "wide space access of BITS address bits, [membase + ADDR + DISP] (masked to MASK-BITS when the build narrows it)"
    `(defun rec-a64-space (load width r addr &optional (disp 0))
       (declare (type u8 load width r addr) (type (signed-byte 64) disp) (ignorable disp))
       ,(if mask-bits
            `(progn
               (if (= disp 0)
                   (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn addr :n 1 :immr 0 :imms ,(1- mask-bits)))
                   (progn
                     (rec-mov-imm +a64-ip0+ (wrap 64 disp))
                     (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn addr :rm +a64-ip0+ :shift 0 :imm6 0))
                     (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn +a64-ip0+ :n 1 :immr 0 :imms ,(1- mask-bits)))))
               (if (= width 128)
                   (rec-a64 (if (= load 1)
                                (a64w ldr-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm +a64-ip0+ :option 3 :s 0)
                                (a64w str-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm +a64-ip0+ :option 3 :s 0)))
                   (progn
                     (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn (rec-reg :membase) :rm +a64-ip0+ :shift 0 :imm6 0))
                     (rec-a64-base-mem (ash width -3) load r +a64-ip0+ 0))))
            `(if (= width 128)
                 (rec-a64 (if (= load 1)
                              (a64w ldr-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm addr :option 3 :s 0)
                              (a64w str-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm addr :option 3 :s 0)))
                 ,(let ((sum '(progn (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn (rec-reg :membase) :rm addr :shift 0 :imm6 0))
                                     (rec-a64-base-mem (ash width -3) load r +a64-ip0+ disp))))
                    ;; FASTMEM: the access itself has one register, which a fault is read from
                    (if fastmem sum `(if (= disp 0) (a64-access (ash width -3) load r (rec-reg :membase) addr :context) ,sum)))))
       nil))

  (defun rec-space-cold-prelude-forms () nil)

  (defun rec-space-a64-call-core (reg-expr bytes-expr next-expr idx-expr)
    "shared AAPCS64 rec-space-wrote(context, REG, BYTES) call and early-exit check"
    `((rec-mov +a64-a1+ ,reg-expr)
      (rec-mov +a64-a0+ (rec-reg :context))
      (rec-mov-imm +a64-a2+ ,bytes-expr)
      (rec-emit-entry-call (entry-address rec-space-wrote) 0)
      (let ((cont (rec-a64-step-continues)))
        (declare (type u32 cont))
        (rec-store-pc (rec-pc-off) ,next-expr)
        (rec-store-pc (rec-npc-off) ,next-expr)
        (rec-exit-with (+ ,idx-expr 1))
        (rec-patch-rel32 cont))))

  (defun rec-space-cold-stub-forms (pc-bits)
    "one out-of-line cold stub's call and exit"
    (declare (ignore pc-bits))
    `(,@(rec-space-a64-call-core '(aref *rec-scold-reg* k) '(aref *rec-scold-bytes* k)
                                 '(aref *rec-scold-next* k) '(aref *rec-scold-idx* k))
      (rec-load-hot)
      (rec-fp-after-c-to (aref *rec-scold-fp* k))
      (rec-emit-jmp (aref *rec-scold-ret* k))))

  (defun rec-space-a64-inline-filter-forms (state inline branch-cond)
    "emit STATE's aligned 64-bit :write-filter inline on A64 from *rec-store-reg* using IP0/IP1
     and one unaliased caller-saved scratch register without perturbing *rec-ntemp*, preserving
     *rec-store-reg* and leaving the condition code set for B.<BRANCH-COND>"
    (let ((pages (getf inline :pages))
          (written (getf inline :written))
          (shift (getf inline :page-shift)))
      `((let ((t1 (rec-space-scratch-reg 255))
              (w-off (slot-offset ,state ,written))
              (p-off (slot-offset ,state ,pages)))
          (declare (type u8 t1) (type u32 w-off p-off))
          (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn *rec-store-reg* :n 1 :immr ,shift :imms 63))
          (rec-mov-imm +a64-ip1+ 1)
          (rec-a64 (a64w lslv-64 :rd +a64-ip1+ :rn +a64-ip1+ :rm +a64-ip0+))
          (if (and (= (logand w-off 7) 0) (< (ash w-off -3) 4096))
              (progn
                (rec-a64-ctx 8 1 t1 w-off)
                (rec-a64 (a64w orr-log-shift-64 :rd t1 :rn t1 :rm +a64-ip1+ :shift 0 :imm6 0))
                (rec-a64-ctx 8 0 t1 w-off)
                (rec-a64-ctx 8 1 +a64-ip0+ p-off))
              (progn
                (rec-mov-imm +a64-ip0+ w-off)
                (a64-access 8 1 t1 (rec-reg :context) +a64-ip0+ :context)
                (rec-a64 (a64w orr-log-shift-64 :rd t1 :rn t1 :rm +a64-ip1+ :shift 0 :imm6 0))
                (a64-access 8 0 t1 (rec-reg :context) +a64-ip0+ :context)
                (cond ((and (< p-off w-off) (< (- w-off p-off) 4096))
                       (rec-a64 (a64-add-word 64 +a64-ip0+ +a64-ip0+ (- w-off p-off) t))
                       (a64-access 8 1 +a64-ip0+ (rec-reg :context) +a64-ip0+ :context))
                      ((and (> p-off w-off) (< (- p-off w-off) 4096))
                       (rec-a64 (a64-add-word 64 +a64-ip0+ +a64-ip0+ (- p-off w-off)))
                       (a64-access 8 1 +a64-ip0+ (rec-reg :context) +a64-ip0+ :context))
                      (t (rec-a64-ctx 8 1 +a64-ip0+ p-off)))))
          (rec-a64 (a64w ands-log-shift-64 :rd +a64-zr+ :rn +a64-ip0+ :rm +a64-ip1+ :shift 0 :imm6 0))
          (rec-a64-bcond ,branch-cond)))))

  (defun rec-space-queue-test-forms (state wanted &optional inline)
    "the test of the filter that branches to a cold stub when a code page was written"
    (if inline
        (rec-space-a64-inline-filter-forms state inline '(a64-cond :ne))
        `((rec-a64-ctx 8 1 +a64-ip0+ (slot-offset ,state ,wanted))
          (rec-a64 (a64w cbnz-64 :rt +a64-ip0+ :imm19 0)))))

  (defun rec-space-skip-test-forms (state wanted wanted-bits &optional inline)
    "the test of the filter that jumps past the call when no code page was written, its jump's end in SKIP"
    (declare (ignore wanted-bits))
    (if inline
        `(,@(rec-space-a64-inline-filter-forms state inline '(a64-cond :eq))
          (setq skip *rec-pos*))
        `((rec-a64-ctx 8 1 +a64-ip0+ (slot-offset ,state ,wanted))
          (rec-a64 (a64w cbz-64 :rt +a64-ip0+ :imm19 0))
          (setq skip *rec-pos*))))

  (defun rec-space-call-forms (next pc-bits)
    "the call of the write hook with the state, the address and the bytes, and its true result leaving the block
     with the instruction counted and pc = npc = NEXT"
    (declare (ignore pc-bits))
    (rec-space-a64-call-core '*rec-store-reg* '*rec-store-bytes* next '*rec-insn-index*)))

;;; ---- 128-bit NEON and scalar-FP layer: vec.lisp's hooks for A64 -------------------------------------------
;;;
;;; AAPCS64 makes V0..V7 and V16..V31 caller-saved (24 full 128-bit NEON registers), derived from the A64
;;; description via HOST-VECTOR-SPLIT: 16 temporaries (V0..V7, V16..V23) and 8 extra aliases (V24..V31).
;;; Every word comes from src/isa/a64 encodings via A64W / A64-FORM-WORD and proved glue forms; static 128-bit
;;; constants live in the 16-byte-aligned literal pool loaded via PC-relative LDR Qt, #imm19.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *a64-gpr-to-v128-tile* nil)

  (defun a64-gpr-to-v128-tile ()
    "the proved A64 :gpr-to-v128 glue tile (FMOV Dd, Xn), cached on first macro expansion"
    (or *a64-gpr-to-v128-tile*
        (let ((p (isel:proved-glue-plan :gpr-to-v128 (isel::isel-host :a64) 64)))
          (setq *a64-gpr-to-v128-tile* (isel::a64-tile-of (second p))))))

  (defun a64-v128-load-check ()
    "verify that A64's proved :v128-load glue plan uses the LDR Qt addressing family"
    (let* ((p (isel:proved-glue-plan :v128-load (isel::isel-host :a64) 64))
           (tl (isel::a64-tile-of (second p))))
      (unless (eq (getf tl :insn) 'isa.a64::ldr-v-q-reg)
        (error "emita64: unexpected :v128-load glue insn ~S" (getf tl :insn)))
      (getf tl :insn)))

  (defun rec-vec-host-extra-forms ()
    "A64-specific scalar-FP and literal-pool helpers expanded inside vec.lisp after rec-vtemp and rec-pool-read"
    '((defun rec-fstate-in (off width)
        "a V temporary loaded with the WIDTH-bit (32 or 64) scalar FP value at [context + OFF]"
        (declare (type u32 off) (type u8 width))
        (let ((r (rec-vtemp)))
          (rec-a64-fctx width 1 r off)
          r))

      (defun rec-fconst-in (width v)
        "a V temporary loaded with the WIDTH-bit (32 or 64) scalar FP constant bit pattern V"
        (declare (type u8 width) (type u64 v))
        (let ((r (rec-vtemp)))
          (rec-mov-imm +a64-ip0+ (if (= width 32) (ldb (byte 32 0) v) v))
          (rec-a64 (if (= width 32)
                       (a64-fmov-word :g2f 32 r +a64-ip0+)
                       (a64-fmov-word :g2f 64 r +a64-ip0+)))
          r))

      (defun rec-vconst-emit (r hi lo)
        "emit PC-relative LDR Qt, #imm19 for 128-bit constant HI:LO into V register R and record its fixup"
        (declare (type u8 r) (type u64 hi lo))
        (rec-a64 (a64w ldr-lit-fpsimd :opc 2 :rt r :imm19 0))
        (rec-pool-read hi lo 0))

      (defun rec-vtrap-check (r)
        "test 128-bit vector trap condition in V register R (any lane nonzero): branch to the slow path ->
         where the CBNZ ends"
        (declare (type u8 r))
        (rec-a64 (a64w umov-advsimd :q 1 :imm5 8 :rn r :rd +a64-ip0+))
        (rec-a64 (a64w umov-advsimd :q 1 :imm5 24 :rn r :rd +a64-ip1+))
        (rec-a64 (a64w orr-log-shift-64 :rd +a64-ip0+ :rn +a64-ip0+ :rm +a64-ip1+ :shift 0 :imm6 0))
        (rec-a64 (a64w cbnz-64 :rt +a64-ip0+ :imm19 0))
        *rec-pos*))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-host-fp-reset-word ()
    "the host's reset FP control register value (FPCR 0 on A64)"
    0)
  (defun rec-host-fp-mode-entry-bytes ()
    "exact byte count emitted by REC-FP-MODE-LOAD at C entry on A64 (3 words = 12 bytes)"
    12))

(defmacro a64-gpr-to-v128-word (dst src)
  "zero-extending 64-bit GPR -> Vd move from A64's proved :gpr-to-v128 glue plan (FMOV Dd, Xn)"
  (a64-form-word (a64-gpr-to-v128-tile) dst (list src)))

(defmacro a64-fmov-word (dir width dst src)
  "scalar FP <-> GPR bit-exact move via the derived fmov-float-gen-* tiles"
  (let ((op (ecase dir
              (:g2f (if (= width 32) "fmov-float-gen-w2s/ft0" "fmov-float-gen-x2d/ft1"))
              (:f2g (if (= width 32) "fmov-float-gen-s2w/ft0" "fmov-float-gen-d2x/ft1")))))
    (a64-form-word (isel::a64-tile-of op) dst (list src))))

(defun rec-a64-vctx (load r off)
  "128-bit load (LOAD 1) or store of V register R at [context + OFF]: scaled LDR/STR Qt, [context, #off]
   when 16-byte aligned and in imm12 range, else register-offset [context, X16]"
  (declare (type u8 load r) (type u32 off))
  (let ((c (rec-reg :context)))
    (declare (type u8 c))
    (if (and (= (logand off 15) 0) (< (ash off -4) 4096))
        (rec-a64 (if (= load 1)
                     (a64w ldr-v-q-uimm :size 0 :rt r :rn c :imm12 (ash off -4))
                     (a64w str-v-q-uimm :size 0 :rt r :rn c :imm12 (ash off -4))))
        (progn
          (rec-mov-imm +a64-ip0+ off)
          (rec-a64 (if (= load 1)
                       (a64w ldr-v-q-reg :size 0 :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)
                       (a64w str-v-q-reg :size 0 :rt r :rn c :rm +a64-ip0+ :option 3 :s 0))))))
  nil)

(defun rec-a64-fctx (width load r off)
  "32-bit or 64-bit scalar FP load (LOAD 1) or store of V register R at [context + OFF]"
  (declare (type u8 width load r) (type u32 off))
  (let* ((c (rec-reg :context))
         (sz (if (= width 32) 2 3))
         (align (if (= width 32) 3 7)))
    (declare (type u8 c sz align))
    (if (and (= (logand off align) 0) (< (ash off (- sz)) 4096))
        (rec-a64 (if (= load 1)
                     (a64w ldr-v-bhsd-uimm :size sz :rt r :rn c :imm12 (ash off (- sz)))
                     (a64w str-v-bhsd-uimm :size sz :rt r :rn c :imm12 (ash off (- sz)))))
        (progn
          (rec-mov-imm +a64-ip0+ off)
          (rec-a64 (if (= load 1)
                       (a64w ldr-v-bhsd-reg :size sz :rt r :rn c :rm +a64-ip0+ :option 3 :s 0)
                       (a64w str-v-bhsd-reg :size sz :rt r :rn c :rm +a64-ip0+ :option 3 :s 0))))))
  nil)

(defun rec-a64-vmem (load r addr)
  "128-bit load (LOAD 1) or store of V register R at flat guest memory [membase, Waddr, UXTW]"
  (declare (type u8 load r addr))
  (rec-a64 (if (= load 1)
               (a64w ldr-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm addr :option 2 :s 0)
               (a64w str-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm addr :option 2 :s 0)))
  nil)

(define-rec-vec-host :a64 rec-a64-vctx (rec-a64 (a64w orr-advsimd-reg :q 1 :rm b :rn a :rd dst)))

(defun rec-g2v (dst src)
  "zero-extending 64-bit GPR -> V-register move via proved :gpr-to-v128 glue (FMOV Dd, Xn)"
  (declare (type u8 dst src))
  (rec-a64 (a64-gpr-to-v128-word dst src))
  nil)

(defun rec-g2f (width dst src)
  "GPR -> scalar FP V-register bit-exact move (FMOV Sd, Wn / FMOV Dd, Xn)"
  (declare (type u8 width dst src))
  (rec-a64 (if (= width 32) (a64-fmov-word :g2f 32 dst src) (a64-fmov-word :g2f 64 dst src)))
  nil)

(defun rec-f2g (width dst src)
  "scalar FP V-register -> GPR bit-exact move (FMOV Wd, Sn / FMOV Xd, Dn)"
  (declare (type u8 width dst src))
  (rec-a64 (if (= width 32) (a64-fmov-word :f2g 32 dst src) (a64-fmov-word :f2g 64 dst src)))
  nil)

(defun rec-pool-patch (at target ib)
  "patch the LDR Qt, #imm19 instruction at AT to point to TARGET via DEFABI-RELOCS :ldr19 + DEFINSN"
  (declare (type u32 at target ib) (ignore ib))
  (rec-patch-code-reloc :a64 isa.a64::a64 :ldr19 at target)
  nil)
