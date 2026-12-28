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
(defconstant +a64-ip0+            16 "X16: the emitter's own register")
(defconstant +a64-ip1+            17 "X17: the emitter's second")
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
  (let* ((x '(:reg isel::a)) (y 'isel::imm)
         (body `(wrap ,width (,(if subtract '- '+) ,x ,y)))
         (tile (a64-glue-form :add-imm (list x y) (if register '(:i64 :i64) '(:i64 (:imm 12 :zext)))
                              body :width width :fields (list (cons y (if register 32 12)))
                              :bindings (and subtract `((,y . (- ,y)))))))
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
        (when (= h 0) (setq zeros (+ zeros 1)))
        (when (= h #xFFFF) (setq ones (+ ones 1)))))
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
    (cond ((and (>= off 0) (= (logand off (- size 1)) 0) (< (ash off (- scale)) 4096))
           (a64-access size load r base (ash off (- scale)) :scaled))
          ((and (>= off -256) (< off 256)) (a64-access size load r base (logand off 511) :unscaled))
          (t (let ((addr (if (and (= load 0) (= r +a64-ip0+)) +a64-ip1+ +a64-ip0+)))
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
  "Xrd = Xrn shifted left (LEFT 1) or right by Xrm's low 7 bits, 0 for 64 or more: LSLV/LSRV into X17 (modulo 64),
   X16 = bit 6 of Xrm minus 1 (0 past 63, all ones below), then AND; RD may be RN or RM, read before it is written"
  (declare (type u8 left rd rn rm))
  (rec-a64 (if (= left 1) (a64w lslv-64 :rd 17 :rn rn :rm rm) (a64w lsrv-64 :rd 17 :rn rn :rm rm)))
  (rec-a64 (a64w ubfm-64 :rd 16 :rn rm :n 1 :immr 6 :imms 6))
  (rec-a64 (a64-add-word 64 16 16 1 t))
  (rec-a64 (a64w and-log-shift-64 :rd rd :rn 17 :rm 16 :shift 0 :imm6 0)))

(defun rec-a64-rev16 (dst src)
  "REV16 Wdst, Wsrc: each halfword's two bytes swapped (X17, the emitter's scratch, takes a swapped store's value)"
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
  :fp-epilogue (when (and (= *rec-aot* 0) (/= *rec-fp-chain-word* +rec-fp-reset+))
                 (rec-fp-mode-load (rec-fp-reset-word)))
  :ret-insn (rec-a64 (a64w ret :rn +a64-lr+))
  :save-frame (progn
                (rec-a64 (a64w stp-64-pre :rt +a64-fp+ :rt2 +a64-lr+ :rn +a64-zr+ :imm7 (wrap 7 (- +a64-frame-slots+))))
                (when (= *rec-chain* 1) (rec-a64 (a64w str-64-uimm :rt +a64-a2+ :rn +a64-zr+ :imm12 +a64-chain-slot-idx+)))
                (rec-a64-emit-callee-saves t))
  :after-save-k (when (and (= *rec-aot* 0) (/= *rec-fp-chain-word* +rec-fp-reset+))
                  (rec-fp-mode-load *rec-fp-chain-word*)))

(defmacro a64-skip () '(rec-a64 (a64w b-uncond :imm26 0)))

(defun rec-mov-u32 (dst src)
  "32-bit zero-extending register move Wdst = Wsrc"
  (declare (type u8 dst src))
  (rec-a64 (a64w orr-log-shift-32 :rd dst :rn +a64-zr+ :rm src :shift 0 :imm6 0)))

(defun rec-a64-lowbit32 (m)
  "lowest set bit of nonzero u32 M"
  (declare (type u32 m))
  (logand m (wrap 32 (- m))))

(defun rec-a64-contig32-p (m)
  "true when nonzero u32 M is a single contiguous run of 1-bits"
  (declare (type u32 m))
  (and (/= m 0)
       (= (logand (wrap 32 (+ m (rec-a64-lowbit32 m))) m) 0)))

(defun rec-a64-logimm32-encode (m)
  "encode any 32-bit circular 1-run mask M (0 < M < #xFFFFFFFF) as (immr << 6) | imms for A64 N=0 logical
   immediates, or #xFFFF when M is not a single circular 32-bit run"
  (declare (type u32 m))
  (cond
    ((or (= m 0) (= m #xFFFFFFFF)) #xFFFF)
    ((rec-a64-contig32-p m)
     (let* ((lo (- (integer-length (rec-a64-lowbit32 m)) 1))
            (ones (logcount m))
            (immr (logand (- 32 lo) 31))
            (imms (- ones 1)))
       (declare (type u8 lo ones immr imms))
       (logior (ash immr 6) imms)))
    ((rec-a64-contig32-p (logxor m #xFFFFFFFF))
     (let* ((inv (logxor m #xFFFFFFFF))
            (zhi (- (integer-length inv) 1))
            (lo (logand (+ zhi 1) 31))
            (ones (- 32 (logcount inv)))
            (immr (logand (- 32 lo) 31))
            (imms (- ones 1)))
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
    (rec-a64 (a64w csel-32 :rd r :rn +a64-ip0+ :rm +a64-ip1+ :cond 1)))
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
    (if (and (>= off 0) (= (logand off (- size 1)) 0) (< off (* size 4096)))
        (a64-access size load r h (ash off (case size (1 0) (2 -1) (t -2))) :scaled)
        (progn (rec-mov-imm +a64-ip0+ (wrap 64 off))
               (a64-access size load r h +a64-ip0+ :context)))))

(defun rec-a64-sub-imm32 (dst src imm)
  "Wdst = Wsrc - IMM (zero-extended): 1 word for 0, #x80000000 (EOR-imm), 12-bit imm, or 12-bit LSL #12"
  (declare (type u8 dst src) (type u32 imm))
  (cond
    ((= imm 0) (rec-mov-u32 dst src))
    ((and (= imm #x80000000) (/= dst +a64-zr+))
     (rec-a64 (a64w eor-log-imm-32 :rd dst :rn src :n 0 :immr 1 :imms 0)))
    ((< imm 4096)
     (rec-a64 (a64w sub-addsub-imm-32 :rd dst :rn src :sh 0 :imm12 imm)))
    ((and (= (logand imm #xFFF) 0) (< (ash imm -12) 4096))
     (rec-a64 (a64w sub-addsub-imm-32 :rd dst :rn src :sh 1 :imm12 (ash imm -12))))
    (t (rec-mov-imm +a64-ip1+ imm)
       (rec-a64 (a64w sub-addsub-shift-32 :rd dst :rn src :rm +a64-ip1+ :shift 0 :imm6 0))))
  nil)

(defun rec-a64-cmp-imm32 (src imm)
  "CMP Wsrc, IMM: 1 word for 12-bit imm or 12-bit LSL #12 (e.g. #x00200000, #x00800000)"
  (declare (type u8 src) (type u32 imm))
  (cond
    ((< imm 4096)
     (rec-a64 (a64w subs-addsub-imm-32 :rd +a64-zr+ :rn src :sh 0 :imm12 imm)))
    ((and (= (logand imm #xFFF) 0) (< (ash imm -12) 4096))
     (rec-a64 (a64w subs-addsub-imm-32 :rd +a64-zr+ :rn src :sh 1 :imm12 (ash imm -12))))
    (t (rec-mov-imm +a64-ip1+ imm)
       (rec-a64 (a64w subs-addsub-shift-32 :rd +a64-zr+ :rn src :rm +a64-ip1+ :shift 0 :imm6 0))))
  nil)

(defun rec-emit-mask-u32 (dst src mask)
  "Wdst = Wsrc & MASK"
  (declare (type u8 dst src) (type u32 mask))
  (rec-a64-and-mask dst src mask))

(defun rec-emit-sext32-guard (k0 k1)
  "branch out unless X_K0 holds a sign-extended 32-bit value (using X_K1 as scratch)"
  (declare (type u8 k0 k1))
  (rec-a64 (a64w sbfm-64 :rd k1 :rn k0 :n 1 :immr 0 :imms 31))
  (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn k0 :rm k1 :shift 0 :imm6 0))
  (rec-a64-bcond 1))

(defun rec-emit-cmp-u32-branch (r imm cond)
  "compare 32-bit unsigned Wr against IMM and branch when COND holds (0: <, 1: >=, 2: >)"
  (declare (type u8 r cond) (type u32 imm))
  (rec-a64-cmp-imm32 r imm)
  (rec-a64-bcond (case cond (0 3) (1 2) (t 8))))

(defun rec-emit-test-u32-nz (r mask)
  "branch out when (Wr & MASK) != 0: 1 word CBNZ for #xFFFFFFFF, 2 words TST-imm + B.NE for any circular
   32-bit 1-run (e.g. #x3, #x1F800000), else mov-imm + TST + B.NE"
  (declare (type u8 r) (type u32 mask))
  (let ((enc (rec-a64-logimm32-encode mask)))
    (declare (type u16 enc))
    (cond
      ((= mask #xFFFFFFFF)
       (rec-a64 (a64w cbnz-32 :rt r :imm19 0))
       *rec-pos*)
      ((/= enc #xFFFF)
       (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn r :n 0 :immr (ash enc -6) :imms (logand enc 63)))
       (rec-a64-bcond 1))
      (t
       (rec-mov-imm +a64-ip1+ mask)
       (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn r :rm +a64-ip1+ :shift 0 :imm6 0))
       (rec-a64-bcond 1)))))

(defun rec-emit-test-u32-z (r mask)
  "branch out when (Wr & MASK) == 0"
  (declare (type u8 r) (type u32 mask))
  (let ((enc (rec-a64-logimm32-encode mask)))
    (declare (type u16 enc))
    (cond
      ((= mask #xFFFFFFFF)
       (rec-a64 (a64w cbz-32 :rt r :imm19 0))
       *rec-pos*)
      ((/= enc #xFFFF)
       (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn r :n 0 :immr (ash enc -6) :imms (logand enc 63)))
       (rec-a64-bcond 0))
      (t
       (rec-mov-imm +a64-ip1+ mask)
       (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn r :rm +a64-ip1+ :shift 0 :imm6 0))
       (rec-a64-bcond 0)))))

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
  :ctx rec-a64-ctx :ip0 +a64-ip0+ :acc 10 :tmp 11 :a0 0 :a1 1
  :sub-imm32-in-place (rec-a64-sub-imm32 dst dst base)
  :sub-imm32-copy (rec-a64-sub-imm32 dst src base)
  :sub-imm32-gpr (rec-a64-sub-imm32 11 11 base)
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
  :xor64 (rec-a64 (a64w eor-log-shift-64 :rd 10 :rn 10 :rm 11 :shift 0 :imm6 0))
  :xor3 (rec-a64 (a64w eor-log-shift-64 :rd dst :rn a :rm b :shift 0 :imm6 0))
  :or64 (rec-a64 (a64w orr-log-shift-64 :rd 10 :rn 10 :rm 11 :shift 0 :imm6 0))
  :guard-finish (progn (rec-a64 (a64w cbnz-64 :rt 10 :imm19 0)) *rec-pos*)
  :save-cell-chain (rec-a64 (a64w stp-64-pre :rt 9 :rt2 15 :rn +a64-zr+ :imm7 #x7E))
  :cell-index-shift (progn (rec-a64 (a64w sub-addsub-shift-64 :rd 1 :rn 9 :rm +a64-ip0+ :shift 0 :imm6 0))
                           (rec-a64 (a64w ubfm-64 :rd 1 :rn 1 :n 1 :immr 5 :imms 63)))
  :restore-cell-chain (rec-a64 (a64w ldp-64-post :rt 9 :rt2 15 :rn +a64-zr+ :imm7 2))
  :fp-wrap-p t
  :guard-call-bnz (progn (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn 0 :n 0 :immr 0 :imms 7))
                         (rec-a64-bcond 1)))

(defun rec-emit-ram-read (width k0 k1 high bswap)
  "read WIDTH bits from guest RAM offset K1 into K0 (and HIGH state slot for 128-bit), optional BSWAP"
  (declare (type u32 width high) (type u8 k0 k1 bswap))
  (case width
    (8 (rec-a64-mem 1 8 k0 k1))
    (16 (rec-a64-mem 1 16 k0 k1)
        (when (= bswap 1) (rec-a64-rev16 k0 k0)))
    (32 (rec-a64-mem 1 32 k0 k1)
        (when (= bswap 1) (rec-a64-rev32 k0 k0)))
    (64 (rec-a64-mem 1 64 k0 k1)
        (when (= bswap 1) (rec-a64-rev64 k0 k0)))
    (t (rec-a64-mem 1 64 k0 k1)
       (rec-a64 (a64-add-word 32 k1 k1 8))
       (rec-a64-mem 1 64 k1 k1)
       (rec-state-out high 64 k1)))
  nil)

(defun rec-emit-ram-write (width v k1 high bswap)
  "write WIDTH bits of V (and HIGH state slot for 128-bit) to guest RAM offset K1, optional BSWAP"
  (declare (type u32 width high) (type u8 v k1 bswap))
  (let ((val v))
    (declare (type u8 val))
    (when (= bswap 1)
      (case width
        (16 (rec-a64-rev16 +a64-ip1+ v) (setq val +a64-ip1+))
        (32 (rec-a64-rev32 +a64-ip1+ v) (setq val +a64-ip1+))
        (64 (rec-a64-rev64 +a64-ip1+ v) (setq val +a64-ip1+))))
    (case width
      (8 (rec-a64-mem 0 8 val k1))
      (16 (rec-a64-mem 0 16 val k1))
      (32 (rec-a64-mem 0 32 val k1))
      (64 (rec-a64-mem 0 64 val k1))
      (t (rec-a64-mem 0 64 v k1)
         (rec-a64-ctx 8 1 v high)
         (rec-a64 (a64-add-word 32 k1 k1 8))
         (rec-a64-mem 0 64 v k1))))
  nil)

(defun rec-emit-window-access (store width r idx base bswap)
  "read (STORE 0) or write (STORE 1) WIDTH bits of R at [membase + IDX + BASE], optional BSWAP"
  (declare (type u8 store r idx bswap) (type u32 width) (type (signed-byte 32) base))
  (let ((b (wrap 32 base)))
    (declare (type u32 b))
    (cond ((= b 0) (rec-mov-u32 +a64-ip0+ idx))
          ((< b 4096) (rec-a64 (a64-add-word 32 +a64-ip0+ idx b)))
          ((and (= (logand b #xFFF) 0) (< (ash b -12) 4096))
           (rec-a64 (a64w add-addsub-imm-32 :rd +a64-ip0+ :rn idx :sh 1 :imm12 (ash b -12))))
          (t (rec-mov-imm +a64-ip0+ b)
             (rec-a64 (a64w add-addsub-shift-32 :rd +a64-ip0+ :rn idx :rm +a64-ip0+ :shift 0 :imm6 0)))))
  (if (= store 1)
      (let ((val r))
        (declare (type u8 val))
        (when (= bswap 1)
          (case width
            (16 (rec-a64-rev16 +a64-ip1+ r) (setq val +a64-ip1+))
            (32 (rec-a64-rev32 +a64-ip1+ r) (setq val +a64-ip1+))
            (64 (rec-a64-rev64 +a64-ip1+ r) (setq val +a64-ip1+))))
        (rec-a64-mem 0 width val +a64-ip0+))
      (progn
        (rec-a64-mem 1 width r +a64-ip0+)
        (when (= bswap 1)
          (case width
            (16 (rec-a64-rev16 r r))
            (32 (rec-a64-rev32 r r))
            (64 (rec-a64-rev64 r r))))))
  nil)

(defun rec-emit-state-branch-zero (off width nz)
  (declare (type u32 off) (type u8 width nz))
  (rec-a64-ctx (rec-slot-bytes width) 1 +a64-ip1+ off)
  (rec-a64 (if (= nz 1) (a64w cbnz-32 :rt +a64-ip1+ :imm19 0)
               (a64w cbz-32 :rt +a64-ip1+ :imm19 0)))
  *rec-pos*)

(define-rec-block-exit 0 a64-skip)

;;; ---- links between blocks (hosts.lisp): a linked block's normal exit goes straight on to the next ----------
;;; X15 holds the chain record and X9 the cell, both scratch at a block's end (every alias stored); the record's
;;; fields: total (u32 at 0), left (u32 at 4), the cell returned from (u64 at 8), native (u32 at 16); a cell's:
;;; entry (u64 at 0), guest pc (u64 at 8), length (u32 at 16).

(defun rec-a64-imm64-fixed (r v)
  "MOVZ and three MOVKs: R = V in four words whatever V is, so that rec-cell-repatch can rewrite them"
  (declare (type u8 r) (type u64 v))
  (rec-a64 (a64-wide-word :zero r 0 (ldb (byte 16 0) v)))
  (dotimes (k 3) (rec-a64 (a64-wide-word :keep r (+ k 1) (ldb (byte 16 (* 16 (+ k 1))) v)))))

(define-rec-cell-repatch 16 9 rec-a64-imm64-fixed)

(defun rec-a64-record-add (off v sub)
  "the chain record's u32 at OFF (X15) plus V, or minus it when SUB is 1 (elided when V = 0)"
  (declare (type u32 off v) (type u8 sub))
  (unless (= v 0)
    (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn 15 :imm12 (ash off -2)))
    (if (< v 4096)
        (rec-a64 (if (= sub 1) (a64-add-word 32 +a64-ip1+ +a64-ip1+ v t)
                     (a64-add-word 32 +a64-ip1+ +a64-ip1+ v)))
        (progn (rec-mov-imm 10 v)
               (rec-a64 (if (= sub 1) (a64-add-word 32 +a64-ip1+ +a64-ip1+ 10 t t)
                            (a64-add-word 32 +a64-ip1+ +a64-ip1+ 10 nil t)))))
    (rec-a64 (a64w str-32-uimm :rt +a64-ip1+ :rn 15 :imm12 (ash off -2))))
  nil)

(defun rec-guard-slot8 (off)
  "link guard that branches out when the 8-bit slot at OFF is nonzero -> where that branch ends
   (uses X10 only; preserves X9 and X15)"
  (declare (type u32 off))
  (rec-a64-ctx 1 1 10 off)
  (rec-a64 (a64w cbnz-32 :rt 10 :imm19 0))
  *rec-pos*)

(defun rec-guard-slot8-mask-or-imm (off8 off-mask off-stat imm)
  "link guard that branches out when the boolean (0/1) 8-bit slot at OFF8 is nonzero AND
   (slot32[OFF-MASK] & (slot32[OFF-STAT] | IMM)) != 0 -> where that branch ends
   (uses X10, X11 and X12; preserves X9 and X15)"
  (declare (type u32 off8 off-mask off-stat imm))
  (rec-a64-ctx 1 1 10 off8)
  (rec-a64 (a64w sub-addsub-shift-32 :rd 10 :rn +a64-zr+ :rm 10 :shift 0 :imm6 0))
  (rec-a64-ctx 4 1 11 off-mask)
  (rec-a64 (a64w and-log-shift-32 :rd 10 :rn 10 :rm 11 :shift 0 :imm6 0))
  (rec-a64-ctx 4 1 11 off-stat)
  (when (/= imm 0)
    (rec-mov-imm 12 imm)
    (rec-a64 (a64w orr-log-shift-32 :rd 11 :rn 11 :rm 12 :shift 0 :imm6 0)))
  (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn 10 :rm 11 :shift 0 :imm6 0))
  (rec-a64-bcond 1))

(defmacro rec-bulk-dst-reg () 10)
(defmacro rec-bulk-src-reg () 11)
(defmacro rec-bulk-tmp-reg () 12)

(defun rec-emit-bulk-mem (kind dst src fill n)
  "inline bulk fill (KIND 1, byte FILL) or forward copy (KIND 2) of N bytes at physical offsets DST (and SRC)
   in [membase + offset]; for KIND 2 returns the overlap-fail branch patch ((u32)(dst - src) < N), else 0"
  (declare (type u8 kind dst src fill) (type u64 n))
  (let ((ov 0))
    (declare (type u32 ov))
    (when (= kind 2)
      ;; the overlap a forward copy gets wrong (or the same address): (u32)(dst - src) < N
      (rec-a64 (a64w sub-addsub-shift-32 :rd 12 :rn dst :rm src :shift 0 :imm6 0))
      (rec-a64-cmp-imm32 12 (wrap 32 n))
      (setq ov (rec-a64-bcond 3))
      (rec-a64 (a64w add-addsub-ext-64 :rd src :rn (rec-reg :membase) :rm src :option 2 :imm3 0)))
    (rec-a64 (a64w add-addsub-ext-64 :rd dst :rn (rec-reg :membase) :rm dst :option 2 :imm3 0))
    (unless (= n 0)
      (rec-mov-imm 13 n)
      (if (= kind 1)
          (progn
            (rec-mov-imm 14 fill)
            (let ((loop-at *rec-pos*))
              (declare (type u32 loop-at))
              (rec-a64 (a64w strb-post :rt 14 :rn dst :imm9 1))
              (rec-a64 (a64w subs-addsub-imm-64 :rd 13 :rn 13 :sh 0 :imm12 1))
              (rec-a64 (a64w b-cond :cond 1 :imm19 (logand (ash (wrap 21 (- loop-at *rec-pos*)) -2) #x7FFFF)))))
          (let ((loop-at *rec-pos*))
            (declare (type u32 loop-at))
            (rec-a64 (a64w ldrb-post :rt 14 :rn src :imm9 1))
            (rec-a64 (a64w strb-post :rt 14 :rn dst :imm9 1))
            (rec-a64 (a64w subs-addsub-imm-64 :rd 13 :rn 13 :sh 0 :imm12 1))
            (rec-a64 (a64w b-cond :cond 1 :imm19 (logand (ash (wrap 21 (- loop-at *rec-pos*)) -2) #x7FFFF))))))
    ov))

(defmacro a64-link-epoch-page (off)
  `(progn
     (rec-a64 (a64w ldrb-uimm :rt 13 :rn 9 :imm12 ,off))
     (rec-a64 (a64w ldr-64-reg :rt 13 :rn 12 :rm 13 :option 3 :s 1))
     (a64-branch-if :ltu 64 11 13)))

(defun rec-emit-link (n cost)
  "a linked block's normal end, its pc stored: N added to the chain's total and COST taken from what is left;
   then straight on to the target block's post-prologue chain entry when its cell matches and fits in what is
   left; else return, the cell recorded for the run loop."
  (declare (type u32 n cost))
  (emit-rec-two-way-link
    :begin (progn
             (rec-a64 (a64w ldr-64-uimm :rt 15 :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
             (rec-a64-record-add 0 n 0)
             (rec-a64-record-add 4 cost 1)
             (rec-a64-record-add 16 *rec-native-before* 0))
    :zero-ret (rec-mov-imm 0 0)
    :load-cell (rec-a64-imm64-fixed 9 (host-code-link-at *rec-cell-now*))
    :guard-byte (progn
                  (rec-a64-ctx 1 1 10 *rec-chain-guard*)
                  (rec-a64 (a64w cbnz-32 :rt 10 :imm19 0))
                  *rec-pos*)
    :step-inst (progn
                 (rec-a64 (a64w ldr-32-uimm :rt 10 :rn 15 :imm12 10))
                 (rec-a64 (a64w add-addsub-shift-64 :rd 9 :rn 9 :rm 10 :shift 0 :imm6 (if (= *rec-link-ways* 2) 6 5))))
    :load-pc (progn
               (if (= *rec-pc-bytes* 8)
                   (rec-a64-ctx 8 1 14 (rec-pc-off))
                   (rec-a64-ctx 4 1 14 (rec-pc-off)))
               (when (>= *rec-link-ctx-off* 0)
                 (rec-a64-ctx 8 1 10 *rec-link-ctx-off*)
                 (rec-a64 (a64w eor-log-shift-64 :rd 14 :rn 14 :rm 10 :shift 0 :imm6 0))))
    :load-entry-zero (progn
                       (rec-a64 (a64w ldr-64-uimm :rt 10 :rn 9 :imm12 0))
                       (rec-a64 (a64w cbz-64 :rt 10 :imm19 0))
                       *rec-pos*)
    :test-key (progn
                (rec-a64 (a64w ldr-64-uimm :rt 11 :rn 9 :imm12 1))
                (a64-branch-if :eq 64 11 14 t))
    :epoch-prep (progn
                  (rec-a64 (a64w ldr-64-uimm :rt 11 :rn 9 :imm12 3))
                  (rec-a64 (a64w ldr-64-uimm :rt 12 :rn 15 :imm12 6)))
    :epoch-page a64-link-epoch-page
    :test-short (progn
                  (rec-a64 (a64w ldr-32-uimm :rt 11 :rn 9 :imm12 4))
                  (rec-a64 (a64w ldr-32-uimm :rt 12 :rn 15 :imm12 1))
                  (a64-branch-if :ltu 32 12 11))
    :emit-hit (progn
                (rec-a64 (a64-add-word 64 10 10
                                       (+ (rec-a64-chain-entry-off)
                                          (if (/= *rec-fp-chain-word* +rec-fp-reset+) 12 0))))
                (rec-a64 (a64w br :rn 10)))
    :advance-way1 (rec-a64 (a64-add-word 64 9 9 32))
    :store-missed (rec-a64 (a64w str-64-uimm :rt 9 :rn 15 :imm12 1))
    :probe (rec-emit-link-probe hit))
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
;; not reach): the guest's pc from the context, X15 the chain record -> X10 the block's entry, counted in the chain
;; record (u32 at 36), or 0. It takes X10 to X14, X16, X17 and X30, as the exit's own code does (X30 is in the
;; block's frame, the pops take it back), and keeps X9 (the cell the run loop fills where it misses) and X15.

(defun rec-probe-stub-write-at (tags entries lens hooks base shift bits &optional (ibtc 0))
  "A64 table probe stub in *rec-code* from 0 -> its length:
   when IBTC /= 0, first checks the L1 direct-mapped 2048x64-bit IBTC (bits [63:36] tag, [35:7] entry, [6:0] len)
   with an unaligned-PC guard when SHIFT > 0 and single 64-bit load (LDAR when multi-threaded, LDR when
   single-threaded); on miss, probes block.lisp's open-addressed Fibonacci hash table with LDAR on tags and
   populates IBTC (STLR when multi-threaded, STR when single-threaded) on hit. Preserves X9, X15, X30."
  (declare (type u64 tags entries lens hooks base ibtc) (type u8 shift bits))
  (setq *rec-pos* 0)
  (let ((ibtc-miss0 0) (ibtc-miss1 0) (ibtc-miss2 0) (skip-fill0 0) (skip-fill1 0) (skip-fill2 0)
        (loop 0) (found 0) (empty 0) (hooked 0) (unfit 0))
    (declare (type u32 ibtc-miss0 ibtc-miss1 ibtc-miss2 skip-fill0 skip-fill1 skip-fill2
                       loop found empty hooked unfit))
    ;; X11: guest PC
    (rec-a64-ctx (if (= *rec-pc-bytes* 8) 8 4) 1 11 (rec-pc-off))
    (setq *rec-probe-stub-keyed-off* *rec-pos*)
    ;; Optional L1 direct-mapped IBTC fast path (preserves X9 cell, X11 pc, X15 chain, X30 lr)
    (when (/= ibtc 0)
      (when (> shift 0)
        (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn 11 :n 0 :immr 0 :imms (- shift 1)))
        (setq ibtc-miss0 (rec-a64-bcond 1)))
      ;; X12 = (pc >> shift) & 2047; X14 = want_tag = pc >> (shift + 11)
      (rec-a64 (a64w ubfm-64 :rd 12 :rn 11 :n 1 :immr shift :imms (+ shift 10)))
      (rec-a64 (a64w ubfm-64 :rd 14 :rn 11 :n 1 :immr (+ shift 11) :imms 63))
      (rec-mov-imm 13 ibtc)
      (if (= (host-rec-one-thread) 0)
          (progn
            (rec-a64 (a64w add-addsub-shift-64 :rd 13 :rn 13 :rm 12 :shift 0 :imm6 3))
            (rec-a64 (a64w ldar-64 :rt 10 :rn 13)))
          (rec-a64 (a64w ldr-64-reg :rt 10 :rn 13 :rm 12 :option 3 :s 1)))
      ;; Check tag == want_tag
      (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn 10 :n 1 :immr 36 :imms 63))
      (setq ibtc-miss1 (a64-branch-if :eq 64 +a64-ip0+ 14 t))
      ;; Check 0 < len <= chain->left  <=>  (u32)(len - 1) < left
      (rec-a64 (a64w ubfm-32 :rd +a64-ip0+ :rn 10 :n 0 :immr 0 :imms 6))
      (rec-a64 (a64-add-word 32 +a64-ip0+ +a64-ip0+ 1 t))
      (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn 15 :imm12 1))
      (setq ibtc-miss2 (a64-branch-if :ltu 32 +a64-ip0+ +a64-ip1+ t))
      ;; IBTC hit: entry = (packed >> 7) & #x1FFFFFFF in 1 UBFX
      (rec-a64 (a64w ubfm-64 :rd 10 :rn 10 :n 1 :immr 7 :imms 35))
      (rec-mov-imm 13 base)
      (rec-a64 (a64w add-addsub-shift-64 :rd 10 :rn 13 :rm 10 :shift 0 :imm6 0))
      (rec-a64-record-add 36 1 0)
      (rec-a64 (a64w ret :rn 30))
      (unless (= ibtc-miss0 0) (rec-patch-rel32 ibtc-miss0))
      (rec-patch-rel32 ibtc-miss1)
      (rec-patch-rel32 ibtc-miss2))
    ;; Open-addressed Fibonacci hash table probe (X11 still holds guest pc)
    (rec-a64 (a64w ubfm-64 :rd 12 :rn 11 :n 1 :immr shift :imms 63))
    (rec-mov-imm 13 #x9E3779B97F4A7C15)
    (rec-a64 (a64w madd-64 :rd 12 :rn 12 :rm 13 :ra +a64-zr+))
    (rec-a64 (a64w ubfm-64 :rd 12 :rn 12 :n 1 :immr (- 64 bits) :imms 63))
    (rec-a64 (a64-add-word 64 11 11 1))
    (rec-mov-imm 13 tags)
    (setq loop *rec-pos*)
    (rec-a64 (a64w add-addsub-shift-64 :rd 14 :rn 13 :rm 12 :shift 0 :imm6 3))
    (rec-a64 (a64w ldar-64 :rt 14 :rn 14))
    (setq found (a64-branch-if :eq 64 14 11))
    (rec-a64 (a64w cbz-64 :rt 14 :imm19 0))
    (setq empty *rec-pos*)
    (rec-a64 (a64-add-word 32 12 12 1))
    (rec-a64 (a64w ubfm-32 :rd 12 :rn 12 :n 0 :immr 0 :imms (- bits 1)))
    (rec-a64-b loop)
    (rec-patch-rel32 found)
    (rec-mov-imm 13 hooks)
    (rec-a64 (a64w ldrb-reg :rt 14 :rn 13 :rm 12 :option 3 :s 0))
    (rec-a64 (a64w cbnz-32 :rt 14 :imm19 0))
    (setq hooked *rec-pos*)
    (rec-mov-imm 13 lens)
    (rec-a64 (a64w ldrb-reg :rt 14 :rn 13 :rm 12 :option 3 :s 0))
    (rec-a64 (a64-add-word 32 14 14 1 t))
    (rec-a64 (a64w ldr-32-uimm :rt 13 :rn 15 :imm12 1))
    (setq unfit (a64-branch-if :ltu 32 14 13 t))
    (rec-mov-imm 13 entries)
    (rec-a64 (a64w ldr-32-reg :rt 10 :rn 13 :rm 12 :option 3 :s 1))
    ;; Populate IBTC on hash hit when entry <= #x1FFFFFFF, aligned, and want_tag <= #x0FFFFFFF
    (when (/= ibtc 0)
      (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn 10 :n 1 :immr 29 :imms 63))
      (rec-a64 (a64w cbnz-64 :rt +a64-ip0+ :imm19 0))
      (setq skip-fill1 *rec-pos*)
      (rec-a64 (a64-add-word 64 +a64-ip0+ 11 1 t))
      (when (> shift 0)
        (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn +a64-ip0+ :n 0 :immr 0 :imms (- shift 1)))
        (setq skip-fill0 (rec-a64-bcond 1)))
      (rec-a64 (a64w ubfm-64 :rd +a64-ip1+ :rn +a64-ip0+ :n 1 :immr (+ shift 11) :imms 63))
      (rec-a64 (a64w ubfm-64 :rd 13 :rn +a64-ip1+ :n 1 :immr 28 :imms 63))
      (rec-a64 (a64w cbnz-64 :rt 13 :imm19 0))
      (setq skip-fill2 *rec-pos*)
      (rec-a64 (a64w ubfm-64 :rd 12 :rn +a64-ip0+ :n 1 :immr shift :imms (+ shift 10)))
      (rec-a64 (a64-add-word 32 14 14 1))
      (rec-a64 (a64w orr-log-shift-64 :rd 14 :rn 14 :rm 10 :shift 0 :imm6 7))
      (rec-a64 (a64w orr-log-shift-64 :rd 14 :rn 14 :rm +a64-ip1+ :shift 0 :imm6 36))
      (rec-mov-imm 13 ibtc)
      (if (= (host-rec-one-thread) 0)
          (progn
            (rec-a64 (a64w add-addsub-shift-64 :rd 13 :rn 13 :rm 12 :shift 0 :imm6 3))
            (rec-a64 (a64w stlr-64 :rt 14 :rn 13)))
          (rec-a64 (a64w str-64-reg :rt 14 :rn 13 :rm 12 :option 3 :s 1)))
      (unless (= skip-fill0 0) (rec-patch-rel32 skip-fill0))
      (rec-patch-rel32 skip-fill1)
      (rec-patch-rel32 skip-fill2))
    (rec-mov-imm 13 base)
    (rec-a64 (a64w add-addsub-shift-64 :rd 10 :rn 13 :rm 10 :shift 0 :imm6 0))
    (rec-a64-record-add 36 1 0)
    (rec-a64 (a64w ret :rn 30))
    (rec-patch-rel32 empty)
    (rec-patch-rel32 hooked)
    (rec-patch-rel32 unfit)
    (rec-mov 10 +a64-zr+)
    (rec-a64 (a64w ret :rn 30)))
  *rec-pos*)

(defun rec-probe-stub-write ()
  "table probe stub (with L1 IBTC *rec-ibtc*) in *rec-code* from 0 -> its length"
  (rec-probe-stub-write-at (host-rec-tags-at *rec-tag*) (host-rec-entries-at *rec-entry*)
                           (host-rec-bytes-at *rec-len*) (host-rec-bytes-at *rec-hook*) (host-code-base)
                           (rec-slot-shift) +rec-slot-bits+ (host-rec-ibtc-at *rec-ibtc*)))

(defun rec-lcode-probe-stub-write-at (ftags fepochs fslots entries lens noprobes base
                                      fast-bits word-shift addr-mask page-shift insn-bytes)
  "local-code fast-table probe stub (lcode.lisp, A64) in *rec-code* from 0 -> its length:
   looks up (inst, pc) in the instance's direct-mapped fast table, checks ftag == pc + 1,
   noprobe[slot] == 0, 0 < len <= left, and stamps[p0] <= fepoch and stamps[p1] <= fepoch ->
   X10 = base + entries[slot] (counted in [x15 + 36]), or 0 on miss. Preserves X9, X15 and X30."
  (declare (type u64 ftags fepochs fslots entries lens noprobes base)
           (type u32 addr-mask insn-bytes)
           (type u8 fast-bits word-shift page-shift))
  (setq *rec-pos* 0)
  (let ((tag-miss 0) (noprobe-miss 0) (unfit 0) (stale0 0) (stale1 0))
    (declare (type u32 tag-miss noprobe-miss unfit stale0 stale1))
    ;; w11: pc & addr-mask
    (rec-a64-ctx 4 1 11 (rec-pc-off))
    (rec-mov-imm 13 addr-mask)
    (rec-a64 (a64w and-log-shift-32 :rd 11 :rn 11 :rm 13 :shift 0 :imm6 0))
    ;; x12: f = (inst << fast-bits) | ((pc >> word-shift) & ((1 << fast-bits) - 1))
    (rec-a64 (a64w ldr-32-uimm :rt 12 :rn 15 :imm12 10))
    (rec-a64 (a64w ubfm-64 :rd 12 :rn 12 :n 1 :immr (- 64 fast-bits) :imms (- 63 fast-bits)))
    (rec-a64 (a64w ubfm-32 :rd 14 :rn 11 :n 0 :immr word-shift :imms (min 31 (- (+ word-shift fast-bits) 1))))
    (rec-a64 (a64w orr-log-shift-64 :rd 12 :rn 12 :rm 14 :shift 0 :imm6 0))
    ;; ftag[f] == pc + 1
    (rec-mov-imm 13 ftags)
    (rec-a64 (a64w ldr-32-reg :rt 14 :rn 13 :rm 12 :option 3 :s 1))
    (rec-a64 (a64-add-word 32 14 14 1 t))
    (setq tag-miss (a64-branch-if :eq 32 14 11 t))
    ;; x16: fepoch[f]; x12: slot = fslot[f]
    (rec-mov-imm 13 fepochs)
    (rec-a64 (a64w ldr-64-reg :rt 16 :rn 13 :rm 12 :option 3 :s 1))
    (rec-mov-imm 13 fslots)
    (rec-a64 (a64w ldr-32-reg :rt 12 :rn 13 :rm 12 :option 3 :s 1))
    ;; noprobe[slot] == 0
    (rec-mov-imm 13 noprobes)
    (rec-a64 (a64w ldrb-reg :rt 14 :rn 13 :rm 12 :option 3 :s 0))
    (rec-a64 (a64w cbnz-32 :rt 14 :imm19 0))
    (setq noprobe-miss *rec-pos*)
    ;; 0 < len <= left (w14 = len - 1 < left unsigned)
    (rec-mov-imm 13 lens)
    (rec-a64 (a64w ldrb-reg :rt 14 :rn 13 :rm 12 :option 3 :s 0))
    (rec-a64 (a64-add-word 32 14 14 1 t))
    (rec-a64 (a64w ldr-32-uimm :rt 13 :rn 15 :imm12 1))
    (setq unfit (a64-branch-if :ltu 32 14 13 t))
    ;; w14: p1 = (((len - 1) << word-shift) + (insn-bytes - 1) + pc) & addr-mask >> page-shift
    (when (> word-shift 0)
      (rec-a64 (a64w ubfm-32 :rd 14 :rn 14 :n 0 :immr (- 32 word-shift) :imms (- 31 word-shift))))
    (when (> insn-bytes 1)
      (rec-a64 (a64-add-word 32 14 14 (- insn-bytes 1))))
    (rec-a64 (a64w add-addsub-shift-32 :rd 14 :rn 14 :rm 11 :shift 0 :imm6 0))
    (rec-mov-imm 13 addr-mask)
    (rec-a64 (a64w and-log-shift-32 :rd 14 :rn 14 :rm 13 :shift 0 :imm6 0))
    (rec-a64 (a64w ubfm-32 :rd 14 :rn 14 :n 0 :immr page-shift :imms 31))
    ;; w11: p0 = pc >> page-shift
    (rec-a64 (a64w ubfm-32 :rd 11 :rn 11 :n 0 :immr page-shift :imms 31))
    ;; check stamps[p0] <= fepoch and stamps[p1] <= fepoch
    (rec-a64 (a64w ldr-64-uimm :rt 13 :rn 15 :imm12 6))
    (rec-a64 (a64w ldr-64-reg :rt 17 :rn 13 :rm 11 :option 3 :s 1))
    (setq stale0 (a64-branch-if :ltu 64 16 17))
    (rec-a64 (a64w ldr-64-reg :rt 17 :rn 13 :rm 14 :option 3 :s 1))
    (setq stale1 (a64-branch-if :ltu 64 16 17))
    ;; x10: base + entries[slot], counted in [x15 + 36]
    (rec-mov-imm 13 entries)
    (rec-a64 (a64w ldr-32-reg :rt 10 :rn 13 :rm 12 :option 3 :s 1))
    (rec-mov-imm 13 base)
    (rec-a64 (a64w add-addsub-shift-64 :rd 10 :rn 13 :rm 10 :shift 0 :imm6 0))
    (rec-a64-record-add 36 1 0)
    (rec-a64 (a64w ret :rn 30))
    ;; miss: x10 = 0
    (rec-patch-rel32 tag-miss)
    (rec-patch-rel32 noprobe-miss)
    (rec-patch-rel32 unfit)
    (rec-patch-rel32 stale0)
    (rec-patch-rel32 stale1)
    (rec-mov 10 +a64-zr+)
    (rec-a64 (a64w ret :rn 30)))
  *rec-pos*)

(define-rec-link-helpers)

(defun rec-emit-link-probe (hit)
  "the table probe of a linked exit (above): its stub called, and on as a cell's hit (HIT, the entry in X10) where
   it found a block; falls through where none may follow"
  (declare (type u32 hit))
  (if (and (= *rec-cell-per-inst* 0) (/= *rec-blk-key-hi* 0))
      (progn
        (rec-a64-ctx (if (= *rec-pc-bytes* 8) 8 4) 1 11 (rec-pc-off))
        (rec-mov-imm +a64-ip0+ *rec-blk-key-hi*)
        (rec-a64 (a64w orr-log-shift-64 :rd 11 :rn 11 :rm +a64-ip0+ :shift 0 :imm6 0))
        (rec-mov-imm +a64-ip0+ (+ *rec-probe-stub* *rec-probe-stub-keyed-off*)))
      (rec-mov-imm +a64-ip0+ (if (= *rec-cell-per-inst* 1) *rec-lcode-probe-stub* *rec-probe-stub*)))
  (rec-a64 (a64w blr :rn +a64-ip0+))
  (rec-a64 (a64w cbnz-64 :rt 10 :imm19 (ash (wrap 21 (- hit *rec-pos*)) -2)))
  nil)

;;; ---- seeds and traps: the interpreter's way beside the native one ------------------------------------

(define-rec-scalar-ops
  :ctx rec-a64-ctx :ip0 +a64-ip0+ :ip1 +a64-ip1+
  :and32 (rec-a64 (a64w and-log-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
  :or32 (rec-a64 (a64w orr-log-shift-32 :rd +a64-ip1+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
  :seed-zero (progn (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                    (rec-a64-bcond 1))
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

(defun rec-emit-entry-call (addr kind)
  "call the runtime entry at ADDR: its address in X16, BLR X16; in an ahead-of-time block a BL whose imm26 the
   object's relocation fills, noted as KIND (rec-aot-note: the BL is the word before *rec-pos*)"
  (declare (type u64 addr) (type u8 kind))
  (if (= *rec-aot* 1)
      (progn (rec-a64 (a64w bl :imm26 0))
             (rec-aot-note addr kind))
      (progn (rec-mov-imm +a64-ip0+ addr)
             (rec-a64 (a64w blr :rn +a64-ip0+))))
  nil)

(defun rec-a64-step-continues ()
  ;; the result is a C bool in w0's low byte: TST W0, #0xFF (ANDS WZR, W0, #0xFF: N 0, immr 0, imms 7)
  (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn +a64-ret0+ :n 0 :immr 0 :imms 7))
  (rec-a64-bcond 0))

(define-rec-call-helpers
  :ctx rec-a64-ctx :ip0 +a64-ip0+ :ip1 +a64-ip1+
  :save-args-fn rec-a64-save-args :restore-args-fn rec-a64-restore-args
  :mask-clear-fn rec-a64-mask-clear :chain-pos-fn rec-a64-chain-pos
  :sp-sub-arg (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ +a64-arg-frame-size+ t))
  :sp-add-arg (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ +a64-arg-frame-size+))
  :save-arg-k (rec-a64 (a64w str-64-uimm :rt r :rn +a64-zr+ :imm12 (+ +a64-arg-save-idx+ k)))
  :load-arg-k (rec-a64 (a64w ldr-64-uimm :rt (+ +a64-a1+ k) :rn +a64-zr+ :imm12 (+ +a64-arg-save-idx+ k)))
  :mask-clear-branch (progn (rec-a64 (a64w ands-log-shift-32 :rd +a64-zr+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                            (rec-a64-bcond 0))
  :load-chain-r (rec-a64 (a64w ldr-64-uimm :rt r :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
  :load-chain-u32 (rec-a64 (a64w ldr-32-uimm :rt r :rn r :imm12 0))
  :add-chain-imm (rec-a64 (a64-add-word 32 r r i))
  :chain-add-native (when (/= delta 0)
                      (rec-a64 (a64w ldr-64-uimm :rt 15 :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
                      (rec-a64-record-add 16 delta 0)))

(define-rec-scalar-calls +a64-a0+ +a64-a1+ +a64-a2+ +a64-ret0+ rec-a64-save-args rec-a64-restore-args rec-a64-step-continues rec-a64-mask-clear
  :fallback-chain t :call-chain t :chain-pos rec-a64-chain-pos)

(defun rec-emit-zero-wait-note (addr pos scratch)
  "record a zero-wait load at block index POS in the u32[2] at ADDR: z[0] += 1, z[1] = chain->total + POS + 1
   (clobbers SCRATCH, +a64-ip0+, +a64-ip1+)"
  (declare (type u64 addr) (type u32 pos) (type u8 scratch))
  (rec-mov-imm scratch addr)
  (rec-a64 (a64w ldr-32-uimm :rt +a64-ip0+ :rn scratch :imm12 0))
  (rec-a64 (a64-add-word 32 +a64-ip0+ +a64-ip0+ 1))
  (rec-a64 (a64w str-32-uimm :rt +a64-ip0+ :rn scratch :imm12 0))
  (rec-a64 (a64w ldr-64-uimm :rt +a64-ip1+ :rn +a64-zr+ :imm12 +a64-chain-slot-idx+))
  (rec-a64 (a64w ldr-32-uimm :rt +a64-ip1+ :rn +a64-ip1+ :imm12 0))
  (rec-a64 (a64-add-word 32 +a64-ip1+ +a64-ip1+ (+ pos 1)))
  (rec-a64 (a64w str-32-uimm :rt +a64-ip1+ :rn scratch :imm12 1))
  nil)

;;; ---- scheduled-frame blocks (state X19 + base cycle X20 + 32-byte scratch [sp + 0..31]) ---------------

(defmacro rec-sched-state-reg () 19)

(defun rec-sched-frame-begin (base-off saved)
  "emit exit epilogue (*rec-exit* = 0) and entry prologue for a scheduled-frame block: state in X19,
   base 64-bit cycle from [state + BASE-OFF] in X20, 32-byte scratch at [sp + 0..31], guest memory (the
   second argument, X1) at [sp + 64]; SAVED a bit for each other callee-saved register the block holds (its
   aliases, REC-ALIASES-SAVED), each at [sp + 80 + 8 k], the frame a multiple of 16 bytes -> entry offset"
  (declare (type u32 base-off saved))
  (let ((frame (+ 80 (* 16 (ash (+ (logcount saved) 1) -1)))))
    (declare (type u32 frame))
    (setq *rec-pos* 0 *rec-exit* 0)
    (let ((k 0))
      (declare (type u32 k))
      (dotimes (r 32)
        (when (logbitp r saved) (rec-a64-base-mem 8 1 r +a64-zr+ (+ 80 (* 8 k))) (setq k (+ k 1)))))
    (rec-a64 (a64w ldp-64-off :rt 19 :rt2 20 :rn +a64-zr+ :imm7 6))
    (rec-a64 (a64w ldp-64-off :rt 29 :rt2 30 :rn +a64-zr+ :imm7 4))
    (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ frame))
    (rec-a64 (a64w ret :rn 30))
    (let ((entry *rec-pos*))
      (declare (type u32 entry))
      (rec-a64 (a64-add-word 64 +a64-zr+ +a64-zr+ frame t))
      (rec-a64 (a64w stp-64-off :rt 29 :rt2 30 :rn +a64-zr+ :imm7 4))
      (rec-a64 (a64w stp-64-off :rt 19 :rt2 20 :rn +a64-zr+ :imm7 6))
      (let ((k 0))
        (declare (type u32 k))
        (dotimes (r 32)
          (when (logbitp r saved) (rec-a64-base-mem 8 0 r +a64-zr+ (+ 80 (* 8 k))) (setq k (+ k 1)))))
      (rec-a64-base-mem 8 0 1 +a64-zr+ 64)
      (rec-mov 19 0)
      (rec-a64-base-mem 8 1 20 19 base-off)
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
  (rec-a64 (a64w ands-log-imm-32 :rd +a64-zr+ :rn 0 :n 0 :immr 0 :imms 7))
  (rec-a64-bcond 0))

(defun rec-sched-load-base (k)
  (declare (type u32 k))
  (cond ((= k 0) (rec-mov 10 20))
        ((< k 4096) (rec-a64 (a64-add-word 64 10 20 k)))
        (t (rec-mov-imm +a64-ip0+ k)
           (rec-a64 (a64w add-addsub-shift-64 :rd 10 :rn 20 :rm +a64-ip0+ :shift 0 :imm6 0))))
  nil)

(defun rec-sched-store-acc64 (off)
  (declare (type u32 off))
  (rec-a64-base-mem 8 0 10 19 off)
  nil)

(define-rec-sched
  :state-reg 19 :stack-reg +a64-zr+ :mem-at 64 :acc 10 :tmp 11 :arg0 0 :arg1 1 :arg2 2
  :imm64 rec-mov-imm :imm32 rec-mov-imm
  :load-mem a64-sched-load :store-mem a64-sched-store
  :add-u32 a64-sched-add-u32 :sub-u32 a64-sched-sub-u32 :and-u32 a64-sched-and-u32)

(defun rec-sched-cmp-base-gt (off k)
  (declare (type u32 off k))
  (rec-sched-load-base k)
  (rec-a64-base-mem 8 1 11 19 off)
  (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn 11 :rm 10 :shift 0 :imm6 0))
  (rec-a64-bcond 8))

(defun rec-sched-cmp-u8-ne (off imm)
  (declare (type u32 off) (type u8 imm))
  (rec-a64-base-mem 1 1 10 19 off)
  (rec-a64-cmp-imm32 10 imm)
  (rec-a64-bcond 1))

(defun rec-sched-cmp-u32-eq (off imm)
  (declare (type u32 off imm))
  (rec-a64-base-mem 4 1 10 19 off)
  (rec-a64-cmp-imm32 10 imm)
  (rec-a64-bcond 0))

(defun rec-sched-store-u8 (off imm)
  (declare (type u32 off) (type u8 imm))
  (rec-mov-imm 10 imm)
  (rec-a64-base-mem 1 0 10 19 off)
  nil)

(defun rec-sched-store-u32 (off imm)
  (declare (type u32 off imm))
  (rec-mov-imm 10 imm)
  (rec-a64-base-mem 4 0 10 19 off)
  nil)

(defun rec-sched-add-u64 (off imm)
  (declare (type u32 off imm))
  (rec-a64-base-mem 8 1 10 19 off)
  (if (< imm 4096)
      (rec-a64 (a64-add-word 64 10 10 imm))
      (progn (rec-mov-imm +a64-ip0+ imm)
             (rec-a64 (a64w add-addsub-shift-64 :rd 10 :rn 10 :rm +a64-ip0+ :shift 0 :imm6 0))))
  (rec-a64-base-mem 8 0 10 19 off)
  nil)

(defun rec-sched-ring32-store (src-off ring-off)
  (declare (type u32 src-off ring-off))
  (rec-a64-base-mem 4 1 11 19 src-off)
  (rec-mov-imm +a64-ip0+ ring-off)
  (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip0+ :rm 10 :shift 0 :imm6 2))
  (a64-access 4 0 11 19 +a64-ip0+ :context)
  nil)

(defun rec-sched-ring32-load (ring-off dst-off)
  (declare (type u32 ring-off dst-off))
  (rec-mov-imm +a64-ip0+ ring-off)
  (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip0+ :rm 10 :shift 0 :imm6 2))
  (a64-access 4 1 11 19 +a64-ip0+ :context)
  (rec-a64-base-mem 4 0 11 19 dst-off)
  nil)

(defun rec-sched-sat-sub-u8 (off imm)
  (declare (type u32 off imm))
  (rec-a64-base-mem 1 1 10 19 off)
  (rec-a64-sub-imm32 10 10 imm)
  (rec-a64 (a64w subs-addsub-imm-32 :rd +a64-zr+ :rn 10 :sh 0 :imm12 0))
  (let ((ok (rec-a64-bcond 10))) ; b.ge (signed >= 0)
    (declare (type u32 ok))
    (rec-mov-imm 10 0)
    (rec-patch-rel32 ok))
  (rec-a64-base-mem 1 0 10 19 off)
  nil)

;;; ---- ahead-of-time host hooks (aot.lisp) --------------------------------------------------------

(defun rec-a64-aot-addr (r sym)
  "register R = the address of symbol SYM: ADRP (noted as kind 4) + ADD"
  (declare (type u8 r) (type u32 sym))
  (rec-a64 (a64w adrp :rd r :immlo 0 :immhi 0))
  (rec-aot-note sym 4)
  (rec-a64 (a64w add-addsub-imm-64 :rd r :rn r :sh 0 :imm12 0))
  nil)

;; rec-aot-patch-branch is derived above by DEFINE-REC-RELOC-PATCHER from DEFABI-RELOCS + DEFINSN.

(defun rec-aot-emit-jump (pc kind)
  "emit an unconditional A64 branch to PC noted as KIND"
  (declare (type u64 pc) (type u8 kind))
  (rec-a64 (a64w b-uncond :imm26 0))
  (rec-aot-note pc kind)
  nil)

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
        (rec-a64 (a64w subs-addsub-imm-64 :rd +a64-zr+ :rn +a64-ip0+ :sh 0 :imm12 (- n 1)))
        (rec-a64 (a64w subs-addsub-imm-32 :rd +a64-zr+ :rn +a64-ip0+ :sh 0 :imm12 (- n 1))))
    (rec-a64 (a64w b-cond :cond 8 :imm19 0))                ; HI
    (rec-aot-note out 5))
  (rec-a64 (a64w adr :rd +a64-ip1+ :immhi 4 :immlo 0))      ; the table, past this and the next three
  (rec-a64 (a64w ldrsw-reg :rt +a64-ip0+ :rn +a64-ip1+ :rm +a64-ip0+ :option 2 :s 1))   ; UXTW 2
  (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
  (rec-a64 (a64w br :rn +a64-ip0+))
  nil)

(defun rec-aot-cmp-npc-jne (pc)
  "compare stored next pc (X17) with PC and emit a skip branch if not equal -> patch pos"
  (declare (type u64 pc))
  (rec-mov-imm +a64-ip0+ pc)
  (a64-branch-if :eq 64 +a64-ip1+ +a64-ip0+ t))

(defun rec-aot-emit-branch-z (reg nz target kind)
  "branch directly to TARGET (noted as KIND) when REG /= 0 (NZ = 1) or REG = 0 (NZ = 0)"
  (declare (type u8 reg nz kind) (type u64 target))
  (rec-a64 (if (= nz 1) (a64w cbnz-64 :rt reg :imm19 0) (a64w cbz-64 :rt reg :imm19 0)))
  (rec-aot-note target kind)
  nil)

(defun rec-aot-emit-branch-z-skip (reg nz)
  "emit a skip branch when REG /= 0 (NZ = 1) or REG = 0 (NZ = 0) -> patch pos"
  (declare (type u8 reg nz))
  (rec-a64 (if (= nz 1) (a64w cbnz-64 :rt reg :imm19 0) (a64w cbz-64 :rt reg :imm19 0)))
  *rec-pos*)

(defun rec-aot-emit-indirect-link (base ncode table-sym text-sym ctx-arg mem-arg)
  "emit inline dense-table tail-jump on the stored next pc (X17)"
  (declare (type u64 base ncode) (type u32 table-sym text-sym) (type u8 ctx-arg mem-arg))
  (emit-rec-aot-indirect-link ctx-arg mem-arg
    :range-check (progn
                   (rec-mov-imm +a64-ip0+ base)
                   (rec-a64 (a64w sub-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                   (rec-mov-imm 9 (* 8 ncode))
                   (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn +a64-ip0+ :rm 9 :shift 0 :imm6 0))
                   (rec-a64-bcond 2))
    :load-entry-zero (progn
                       (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn +a64-ip0+ :n 1 :immr 3 :imms 63))
                       (rec-a64-aot-addr 9 table-sym)
                       (rec-a64 (a64w ldr-32-reg :rt 9 :rn 9 :rm +a64-ip0+ :option 3 :s 1))
                       (rec-a64 (a64w cbz-32 :rt 9 :imm19 0))
                       *rec-pos*)
    :compute-target (progn
                      (rec-a64-aot-addr 10 text-sym)
                      (rec-a64 (a64w add-addsub-shift-64 :rd 10 :rn 10 :rm 9 :shift 0 :imm6 0))
                      (rec-a64 (a64w sub-addsub-imm-64 :rd 10 :rn 10 :sh 0 :imm12 1)))
    :jump-target (rec-a64 (a64w br :rn 10)))
  nil)

(defun rec-aot-jump-len () 4)

(define-rec-fixed-frame-aot +a64-ip1+)

(define-rec-aot-indirect-stubs
  :ctx rec-a64-ctx :ip1 +a64-ip1+ :a0 0
  :range-check (progn
                 (rec-mov-imm +a64-ip0+ base)
                 (rec-a64 (a64w sub-addsub-shift-64 :rd +a64-ip0+ :rn +a64-ip1+ :rm +a64-ip0+ :shift 0 :imm6 0))
                 (rec-mov-imm 9 (* 8 ncode))
                 (rec-a64 (a64w subs-addsub-shift-64 :rd +a64-zr+ :rn +a64-ip0+ :rm 9 :shift 0 :imm6 0))
                 (rec-a64-bcond 2))
  :load-entry-zero (progn
                     (rec-a64 (a64w ubfm-64 :rd +a64-ip0+ :rn +a64-ip0+ :n 1 :immr 3 :imms 63))
                     (rec-a64-aot-addr 9 table-sym)
                     (rec-a64 (a64w ldr-32-reg :rt 9 :rn 9 :rm +a64-ip0+ :option 3 :s 1))
                     (rec-a64 (a64w cbz-32 :rt 9 :imm19 0))
                     *rec-pos*)
  :compute-target (progn
                    (rec-a64-aot-addr 10 text-sym)
                    (rec-a64 (a64w add-addsub-shift-64 :rd 10 :rn 10 :rm 9 :shift 0 :imm6 0))
                    (if (> save-k 0)
                        (rec-a64 (a64w add-addsub-imm-64 :rd 10 :rn 10 :sh 0 :imm12 (- save-k 1)))
                        (rec-a64 (a64w sub-addsub-imm-64 :rd 10 :rn 10 :sh 0 :imm12 1))))
  :jump-target (rec-a64 (a64w br :rn 10)))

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
                      (let ((differ (rec-a64-bcond 1)) (done 0))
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

(defun rec-a64-aot-fp-ctx (load double v g)
  "LDR or STR of D<V> (DOUBLE 1) or S<V> at guest register G's slot in the state"
  (declare (type u8 load double v) (type u16 g))
  (let ((off (rec-gpr-off g)) (c (rec-reg :context)))
    (declare (type u32 off) (type u8 c))
    (rec-a64 (if (= load 1)
                 (if (= double 1)
                     (a64w ldr-v-bhsd-uimm :size 3 :rt v :rn c :imm12 (ash off -3))
                     (a64w ldr-v-bhsd-uimm :size 2 :rt v :rn c :imm12 (ash off -2)))
                 (a64w str-v-bhsd-uimm :size 3 :rt v :rn c :imm12 (ash off -3)))))
  nil)

(defmacro define-a64-aot-hcall ()
  "derive A64 host-call FP argument/return marshalling and return extension from DEFABI"
  (let* ((a (abi-of-host :a64))
         (fregs (mapcar #'abi-float-reg-number (abi-args a :float)))
         (ri (abi-reg-number a (first (abi-results a :int))))
         (rf (abi-float-reg-number (first (abi-results a :float)))))
    `(progn
       (defun rec-aot-hcall-fp-arg (double v g)
         "load float (DOUBLE 0) or double (DOUBLE 1) argument V from guest register G's slot (DEFABI)"
         (declare (type u8 double v) (type u16 g))
         (let ((hw (case v
                     ,@(loop for r in (butlast fregs) for i from 0 collect `(,i ,r))
                     (t ,(car (last fregs))))))
           (declare (type u8 hw))
           (rec-a64-aot-fp-ctx 1 double hw g)))

       (defun rec-aot-hcall-ret-fp (double g)
         "store float (DOUBLE 0) or double (DOUBLE 1) return value into guest register G (DEFABI)"
         (declare (type u8 double) (type u16 g))
         (if (= double 1)
             (rec-a64-aot-fp-ctx 0 1 ,rf g)
             (progn (rec-a64 (a64w fmov-float-gen-s2w :ftype 0 :rd ,ri :rn ,rf))
                    (rec-store-gpr g ,ri)))
         nil)

       (defun rec-aot-extend-ret (kind)
         "extend narrow integer return in the ABI result register to 64 bits: KIND 0=s8 1=u8 2=s16 3=u16 4=s32 5=u32"
         (declare (type u8 kind))
         (case kind
           (0 (rec-a64 (a64w sbfm-64 :rd ,ri :rn ,ri :n 1 :immr 0 :imms 7)))
           (1 (rec-a64 (a64w ubfm-32 :rd ,ri :rn ,ri :n 0 :immr 0 :imms 7)))
           (2 (rec-a64 (a64w sbfm-64 :rd ,ri :rn ,ri :n 1 :immr 0 :imms 15)))
           (3 (rec-a64 (a64w ubfm-32 :rd ,ri :rn ,ri :n 0 :immr 0 :imms 15)))
           (4 (rec-a64 (a64w sbfm-64 :rd ,ri :rn ,ri :n 1 :immr 0 :imms 31)))
           (5 (rec-a64 (a64w orr-log-shift-32 :rd ,ri :rn +a64-zr+ :rm ,ri :shift 0 :imm6 0))))
         nil))))
(define-a64-aot-hcall)

(defmacro define-a64-aot-thunk ()
  "derive REC-AOT-EMIT-THUNK from DEFABI via core:plan-thunk-frame (no hardcoded arg register lists or offsets)"
  (let* ((tf (plan-thunk-frame (abi-of-host :a64) :max-int 6 :max-float 8 :save-base :abi))
         (fp (getf tf :fp))
         (lr (getf tf :link))
         (fwords (ash (getf tf :frame-bytes) -3))
         (a0 (getf tf :call-arg0))
         (a1 (getf tf :call-arg1))
         (ri (getf tf :ret-int))
         (rf (getf tf :ret-float))
         (sbase (getf tf :save-base)))
    `(defun rec-aot-emit-thunk ()
       "emit the A64 C-to-CBC thunk into *rec-code* derived from core:plan-thunk-frame"
       (setq *rec-pos* 0 *rec-aot-nrel* 0)
       (rec-a64 (a64w stp-64-pre :rt ,fp :rt2 ,lr :rn +a64-zr+ :imm7 (wrap 7 ,(- fwords))))
       ,@(loop for (r1 r2 off) in (getf tf :int-pairs)
               collect (if r2
                           `(rec-a64 (a64w stp-64-off :rt ,r1 :rt2 ,r2 :rn +a64-zr+ :imm7 ,(ash off -3)))
                           `(rec-a64 (a64w str-64-uimm :rt ,r1 :rn +a64-zr+ :imm12 ,(ash off -3)))))
       ,@(loop for (r1 r2 off) in (getf tf :float-pairs)
               collect (if r2
                           `(rec-a64 (a64w stp-fpsimd-simdfp-offset :opc 1 :rt ,r1 :rt2 ,r2 :rn +a64-zr+
                                           :imm7 ,(ash off -3)))
                           `(rec-a64 (a64w str-v-bhsd-uimm :size 3 :rt ,r1 :rn +a64-zr+ :imm12 ,(ash off -3)))))
       (rec-a64 (a64w adrp :rd ,a0 :immlo 0 :immhi 0))
       (rec-aot-note 0 4)
       (rec-a64 (a64w add-addsub-imm-64 :rd ,a0 :rn ,a0 :sh 0 :imm12 0))
       (rec-a64 (a64w add-addsub-imm-64 :rd ,a1 :rn +a64-zr+ :sh 0 :imm12 ,sbase))
       (rec-a64 (a64w bl :imm26 0))
       (rec-aot-note 0 0)
       (rec-a64 (a64w fmov-float-gen-x2d :ftype 1 :rd ,rf :rn ,ri))
       (rec-a64 (a64w ldp-64-post :rt ,fp :rt2 ,lr :rn +a64-zr+ :imm7 ,fwords))
       (rec-a64 (a64w ret :rn ,lr))
       nil)))
(define-a64-aot-thunk)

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
         (if (< off 4096)
             (rec-a64 (a64-add-word 64 +a64-ip0+ (rec-reg :context) off))
             (progn
               (rec-mov-imm +a64-ip0+ off)
               (rec-a64 (a64w add-addsub-shift-64 :rd +a64-ip0+ :rn (rec-reg :context) :rm +a64-ip0+ :shift 0 :imm6 0))))
         (if (= width 128)
             (rec-a64 (if (= load 1)
                          (a64w ldr-v-q-reg :size 0 :rt r :rn +a64-ip0+ :rm addr :option 3 :s 0)
                          (a64w str-v-q-reg :size 0 :rt r :rn +a64-ip0+ :rm addr :option 3 :s 0)))
             (a64-access (ash width -3) load r +a64-ip0+ addr :context)))
       nil))

  (defun rec-space-wide-access-forms (bits &optional fastmem)
    "wide space access of BITS address bits"
    `(defun rec-a64-space (load width r addr &optional (disp 0))
       (declare (type u8 load width r addr) (type (signed-byte 64) disp) (ignorable disp))
       (if (= width 128)
           (rec-a64 (if (= load 1)
                        (a64w ldr-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm addr :option 3 :s 0)
                        (a64w str-v-q-reg :size 0 :rt r :rn (rec-reg :membase) :rm addr :option 3 :s 0)))
           ,(cond (fastmem '(progn (rec-a64 (a64w add-addsub-shift :sf 1 :rd +a64-ip0+ :rn (rec-reg :membase) :rm addr :shift 0 :imm6 0))
                                   (rec-a64-base-mem (ash width -3) load r +a64-ip0+ disp)))
                  ((= bits 64) '(rec-a64-base-mem (ash width -3) load r addr disp))
                  (t '(a64-access (ash width -3) load r (rec-reg :membase) addr :context))))
       nil))

  (defun rec-space-cold-prelude-forms () nil)

  (defun rec-space-cold-stub-forms (pc-bits)
    "one out-of-line cold stub's call and exit"
    (declare (ignore pc-bits))
    `((rec-mov 1 (aref *rec-scold-reg* k))
      (rec-mov 0 (rec-reg :context))
      (rec-mov-imm 2 (aref *rec-scold-bytes* k))
      (rec-emit-entry-call (entry-address rec-space-wrote) 0)
      (let ((cont (rec-a64-step-continues)))
        (declare (type u32 cont))
        (rec-store-pc (rec-pc-off) (aref *rec-scold-next* k))
        (rec-store-pc (rec-npc-off) (aref *rec-scold-next* k))
        (rec-exit-with (+ (aref *rec-scold-idx* k) 1))
        (rec-patch-rel32 cont))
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
      `((let ((t1 255)
              (w-off (slot-offset ,state ,written))
              (p-off (slot-offset ,state ,pages)))
          (declare (type u8 t1) (type u32 w-off p-off))
          (dotimes (i +rec-nscratch+)
            (let ((r (aref *rec-scratch* i)))
              (declare (type u8 r))
              (when (and (= t1 255) (not (logbitp i *rec-alias-scratch*)) (/= r *rec-store-reg*))
                (setq t1 r))))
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
        (rec-space-a64-inline-filter-forms state inline 1)
        `((rec-a64-ctx 8 1 +a64-ip0+ (slot-offset ,state ,wanted))
          (rec-a64 (a64w cbnz-64 :rt +a64-ip0+ :imm19 0)))))

  (defun rec-space-skip-test-forms (state wanted wanted-bits &optional inline)
    "the test of the filter that jumps past the call when no code page was written, its jump's end in SKIP"
    (declare (ignore wanted-bits))
    (if inline
        `(,@(rec-space-a64-inline-filter-forms state inline 0)
          (setq skip *rec-pos*))
        `((rec-a64-ctx 8 1 +a64-ip0+ (slot-offset ,state ,wanted))
          (rec-a64 (a64w cbz-64 :rt +a64-ip0+ :imm19 0))
          (setq skip *rec-pos*))))

  (defun rec-space-call-forms (next pc-bits)
    "the call of the write hook with the state, the address and the bytes, and its true result leaving the block
     with the instruction counted and pc = npc = NEXT"
    (declare (ignore pc-bits))
    ;; AAPCS64: x0 = cpu (context is callee-saved x19), w1 = addr, w2 = nbytes
    `((rec-mov 1 *rec-store-reg*)
      (rec-mov 0 (rec-reg :context))
      (rec-mov-imm 2 *rec-store-bytes*)
      (rec-emit-entry-call (entry-address rec-space-wrote) 0)
      ;; result is C bool in w0's low byte: TST W0, #0xFF; B.EQ cont
      (let ((cont (rec-a64-step-continues)))
        (declare (type u32 cont))
        (rec-store-pc (rec-pc-off) ,next)
        (rec-store-pc (rec-npc-off) ,next)
        (rec-exit-with (+ *rec-insn-index* 1))
        (rec-patch-rel32 cont)))))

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

(defmacro a64-vmov-word (dst src)
  "128-bit V-register copy (ORR Vd.16B, Vn.16B, Vn.16B) from the derived orr-advsimd-reg/q1 tile"
  (a64-form-word (isel::a64-tile-of "orr-advsimd-reg/q1") dst (list src src)))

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

(define-rec-vec-host :a64 rec-a64-vctx (rec-a64 (a64-vmov-word dst src)))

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
